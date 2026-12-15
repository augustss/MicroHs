#include <errno.h>
#include <pthread.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include "HsFFI.h"
#include "mhsffi.h"
#include "FFICallback_stub.h"
#include "fficallback.h"

static pthread_t fc_first;

int
fc_threads(void)
{
  return WANT_THREADS;
}

int
fc_init(void)
{
  fc_first = pthread_self();
  return 0;
}

/* Safe C call that checks it is on another OS thread and calls a pure export. */
int
fc_other_cb(void)
{
  int other = !pthread_equal(pthread_self(), fc_first);
  intptr_t r = hs_pure(3, 4);
  return (r == 12 ? 2 : 0) | (other ? 1 : 0);
}

static int
fc_sample_fn(int x)
{
  return x + 100;
}

/* Exercises all argument/result types across a pool-thread callback. */
double
fc_values(intptr_t i, uintptr_t w, int64_t i64, uint64_t w64, double d, float f, int *p)
{
  double s = hs_sum(i, w, i64, w64, d, f, p);
  hs_unit(p);
  HsFunPtr fp = hs_funptr((HsFunPtr)fc_sample_fn);
  if (fp != (HsFunPtr)fc_sample_fn)
    return -1.0;
  return s;
}

int
fc_block_cb(int n)
{
  return (int)hs_block(n);
}

/* Deep re-entrancy: C -> Haskell -> C -> Haskell -> ... */
int
fc_ping(int n)
{
  if (n <= 0)
    return 0;
  return n + (int)hs_pong(n - 1);
}

/* Concurrent pool-thread callbacks. */
int
fc_par(int i)
{
  usleep(5000);
  return (int)hs_par(i);
}

/* apply_sp, hs_perform_gc, and hs_free_stable_ptr from a pool thread. */
int
fc_apply_sp(uintptr_t sp)
{
  char *ret = (char *)apply_sp((uvalue_t)sp, (void *)"pool");
  int ok = (ret != NULL && strcmp(ret, "hi:pool") == 0) ? 1 : 0;
  free(ret);
  hs_perform_gc();
  hs_free_stable_ptr((HsStablePtr)sp);
  return ok;
}

/* errno propagation: Haskell -> pool C -> Haskell callback -> pool C -> Haskell. */
int
fc_errno_cb(int e_to_hs, int e_from_hs)
{
  int e0 = errno;
  errno = e_to_hs;
  int from_hs = (int)hs_errno_cb(e_from_hs);
  int e1 = errno;
  errno = 44;
  return e0 * 10000 + from_hs * 100 + e1;
}

int
fc_deadlock_cb(void)
{
  return (int)hs_deadlock_cb();
}

static void *
ext_thread_main(void *arg)
{
  int n = *(int *)arg;
  *(int *)arg = (int)hs_block(n);
  return NULL;
}

/* External (non-pool) pthread calling back into Haskell. */
int
fc_ext_pthread(int n)
{
  pthread_t thr;
  int val = n;
  if (pthread_create(&thr, NULL, ext_thread_main, &val) != 0)
    return -1;
  if (pthread_join(thr, NULL) != 0)
    return -2;
  return val;
}

/* Non-blocking callback from an unsafe import on the evaluator OS thread. */
int
fc_unsafe_cb(int n)
{
  int x = 0;
  hs_unit(&x);
  return (int)hs_pure(n, 6) + x;
}
