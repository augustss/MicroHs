#pragma once

#include "config.h"

/* Call foreign imports that are marked safe on other OS threads, see mhs_ffi_call(). */
#if !defined(WANT_THREADS)
#define WANT_THREADS 0
#endif

#include <inttypes.h>
#include <stddef.h>
#include <stdlib.h>
#include <time.h>
#if WANT_MATH
#include <math.h>
#endif  /* WANT_MATH */

#if INTPTR_MAX == 0x7fff
#define WORD_SIZE 16
#elif INTPTR_MAX == 0x7fffffff
#define WORD_SIZE 32
#elif INTPTR_MAX == 0x7fffffffffffffff
#define WORD_SIZE 64
#else
#error Unknown WORD_SIZE
#endif

typedef double flt64_t;
typedef float flt32_t;

struct node;
typedef intptr_t value_t;       /* Make value the same size as pointers, since they are in a union */
typedef uintptr_t uvalue_t;     /* Make unsigned value the same size as pointers, since they are in a union */
typedef intptr_t stackptr_t;    /* Index into stack */
typedef void (*HsFunPtr)(void);

#define VALUE_MIN INTPTR_MIN

typedef int from_t;
typedef from_t (*funptr_t)(int);
struct ffi_entry {
  const char *ffi_name;
  int         ffi_arity;
  funptr_t    ffi_fun;
};
extern const struct ffi_entry *xffi_table;

struct ffe_entry {
  const char  *ffe_name;
  struct node *ffe_value;
};
extern struct ffe_entry *xffe_table;

from_t mhs_from_Double(intptr_t, int, flt64_t);
from_t mhs_from_Float(intptr_t, int, flt32_t);
from_t mhs_from_Int(intptr_t, int, intptr_t);
from_t mhs_from_Bool(intptr_t, int, intptr_t);
from_t mhs_from_Int64(intptr_t, int, int64_t);
from_t mhs_from_Word(intptr_t, int, uintptr_t);
from_t mhs_from_Word8(intptr_t, int, uintptr_t);
from_t mhs_from_Word64(intptr_t, int, uint64_t);
from_t mhs_from_Ptr(intptr_t, int, void *);
from_t mhs_from_FunPtr(intptr_t, int, HsFunPtr);
from_t mhs_from_CChar(intptr_t, int, char);
from_t mhs_from_CSChar(intptr_t, int, signed char);
from_t mhs_from_CUChar(intptr_t, int, unsigned char);
from_t mhs_from_CShort(intptr_t, int, short);
from_t mhs_from_CUShort(intptr_t, int, unsigned short);
from_t mhs_from_CInt(intptr_t, int, int);
from_t mhs_from_CUInt(intptr_t, int, unsigned int);
from_t mhs_from_CLong(intptr_t, int, long);
from_t mhs_from_CULong(intptr_t, int, unsigned long);
from_t mhs_from_CLLong(intptr_t, int, long long);
from_t mhs_from_CULLong(intptr_t, int, unsigned long long);
from_t mhs_from_CSize(intptr_t, int, size_t);
from_t mhs_from_CTime(intptr_t, int, time_t); /* XXX wrong */
// not on MacOS void mhs_from_CSSize(intptr_t, int, ssize_t);
from_t mhs_from_CIntPtr(intptr_t, int, intptr_t);
from_t mhs_from_CUIntPtr(intptr_t, int, uintptr_t);
from_t mhs_from_Unit(intptr_t, int);
#if defined(__EMSCRIPTEN__)
from_t mhs_from_JSVal(intptr_t, int, int);
#endif

flt64_t            mhs_to_Double(intptr_t, int);
flt32_t            mhs_to_Float(intptr_t, int);
intptr_t           mhs_to_Int(intptr_t, int);
intptr_t           mhs_to_Bool(intptr_t, int);
int64_t            mhs_to_Int64(intptr_t, int);
uintptr_t          mhs_to_Word(intptr_t, int);
uint8_t            mhs_to_Word8(intptr_t, int);
uint64_t           mhs_to_Word64(intptr_t, int);
void*              mhs_to_Ptr(intptr_t, int);
HsFunPtr           mhs_to_FunPtr(intptr_t, int);
char               mhs_to_CChar(intptr_t, int);
signed char        mhs_to_CSChar(intptr_t, int);
unsigned char      mhs_to_CUChar(intptr_t, int);
short              mhs_to_CShort(intptr_t, int);
unsigned short     mhs_to_CUShort(intptr_t, int);
int                mhs_to_CInt(intptr_t, int);
unsigned int       mhs_to_CUInt(intptr_t, int);
long               mhs_to_CLong(intptr_t, int);
unsigned long      mhs_to_CULong(intptr_t, int);
long long          mhs_to_CLLong(intptr_t, int);
unsigned long long mhs_to_CULLong(intptr_t, int);
size_t             mhs_to_CSize(intptr_t, int);
time_t             mhs_to_CTime(intptr_t, int); /* XXX wrong */
// ssize_t            mhs_to_CSSize(intptr_t, int);
intptr_t           mhs_to_CIntPtr(intptr_t, int);
uintptr_t          mhs_to_CUIntPtr(intptr_t, int);
#if defined(__EMSCRIPTEN__)
uintptr_t          mhs_to_HsStablePtr(intptr_t, int);
int                mhs_to_JSVal(intptr_t, int);
#endif

#if defined(__EMSCRIPTEN__)
/* MicroHs.FFI compiles the code of a foreign import javascript to an MHS_EM_JS
 * function.  It is emscripten's _EM_JS, what EM_JS expands to, which takes the
 * code as a C string, so the code need not consist of C tokens.  _EM_JS is not
 * documented, so the dependency on it is kept here, and an emscripten without
 * it fails to compile with this message. */
#include <emscripten/em_js.h>
#if !defined(_EM_JS)
#error "foreign import javascript needs _EM_JS from emscripten/em_js.h"
#endif
#define MHS_EM_JS(ret, c_name, js_name, params, code) _EM_JS(ret, c_name, js_name, params, code)
#endif

/* The JavaScript FFI (GHC.Wasm.Prim); does nothing without JavaScript. */
void       js_free_jsval(void *);

void       ffe_push(struct node *);
void       ffe_pop(void);
stackptr_t ffe_alloc(void);
void       ffe_apply(void);
stackptr_t ffe_eval(void);
stackptr_t ffe_exec(void);
void       gc_check(size_t);

void *     apply_sp(uvalue_t, void *);

#if WANT_THREADS
/*
 * A foreign import that is marked safe (or interruptible) is called on another
 * OS thread when other Haskell threads can run in the meantime.
 * The values that go between the two OS threads are C values, in slots of this
 * type; every member fills a slot, so two calls have the same arguments exactly
 * when their slots have the same bytes.  A pointer is kept as a uintptr_t in u,
 * a float in d, and any integer in i or u.
 */
union mhs_ffi_val {
  int64_t  i;
  uint64_t u;
  flt64_t  d;
};

/*
 * Make a foreign call: run(vals) calls the C function with the arguments
 * vals[0] .. vals[nargs-1], and stores its result (if any) in vals[nargs].
 * The call is made either on this OS thread, or on another one while the Haskell
 * thread waits.  A waiting Haskell thread is rescheduled, so mhs_ffi_call() does
 * not return then; when the call is done the thread executes the import again,
 * and this second mhs_ffi_call() returns with the result.
 */
void       mhs_ffi_call(void (*run)(union mhs_ffi_val *), union mhs_ffi_val *vals, int nargs);
#endif  /* WANT_THREADS */
