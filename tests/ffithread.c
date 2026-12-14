#include <errno.h>
#include <fcntl.h>
#include <pthread.h>
#include <unistd.h>
#include "mhsffi.h"
#include "ffithread.h"

/* Does the runtime make the calls of safe imports on other OS threads? */
int
ft_threads(void)
{
  return WANT_THREADS;
}

/* A gate: ft_wait() blocks until ft_release() lets one caller through.
 * The callers tell through a second pipe when they come and go, which
 * ft_inside() adds up. */
static int gate[2], tell[2];
static pthread_t ft_first;

int
ft_init(void)
{
  ft_first = pthread_self();
  if (pipe(gate) < 0 || pipe(tell) < 0)
    return -1;
  return fcntl(tell[0], F_SETFL, O_NONBLOCK);
}

/* Is this another OS thread than the one that called ft_init()? */
int
ft_other(void)
{
  return !pthread_equal(pthread_self(), ft_first);
}

static void
ft_put(int fd, int v)
{
  signed char c = (signed char)v;
  if (write(fd, &c, 1) != 1)
    _exit(1);
}

int
ft_wait(int x)
{
  signed char c;
  ft_put(tell[1], 1);
  if (read(gate[0], &c, 1) != 1)
    _exit(1);
  ft_put(tell[1], -1);
  return x + c;
}

void
ft_release(int v)
{
  ft_put(gate[1], v);
}

/* A call that takes a while, and then lets a caller through. */
void
ft_release_later(int v)
{
  usleep(20000);
  ft_put(gate[1], v);
}

/* The number of callers that are in ft_wait().
 * Only for the OS thread that runs Haskell, i.e., an unsafe import. */
int
ft_inside(void)
{
  static int inside = 0;
  signed char c;
  while (read(tell[0], &c, 1) == 1)
    inside += c;
  return inside;
}

/* Arguments and results of each kind. */
double
ft_sum(intptr_t i, uintptr_t w, int64_t i64, uint64_t w64, double d, float f)
{
  return (double)i + (double)w + (double)i64 + (double)w64 + d + (double)f;
}

float
ft_half(float f)
{
  return f / 2;
}

void *
ft_next(void *p)
{
  return (char *)p + 1;
}

void
ft_store(int *p, int v)
{
  *p = v;
}

int
ft_fail(int e)
{
  errno = e;
  return -1;
}

/* Returns the errno of the caller, and sets it. */
int
ft_errno(int e)
{
  int old = errno;
  errno = e;
  return old;
}

int
ft_twice(int x)
{
  return 2 * x;
}

int
ft_apply(ft_fun f, int x)
{
  return ((int (*)(int))f)(x);
}

ft_fun
ft_pick(int n)
{
  return n ? (ft_fun)ft_twice : 0;
}
