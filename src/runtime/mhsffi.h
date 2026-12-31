#pragma once

#include "config.h"

/* Call foreign imports that are not marked unsafe on other OS threads, see mhs_ffi_call(). */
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
struct engine;
typedef intptr_t value_t;       /* Make value the same size as pointers, since they are in a union */
typedef uintptr_t uvalue_t;     /* Make unsigned value the same size as pointers, since they are in a union */
typedef intptr_t stackptr_t;    /* Index into stack */
#if !defined(MHS_HSFUNPTR_TYPEDEF)
#define MHS_HSFUNPTR_TYPEDEF
typedef void (*HsFunPtr)(void);
#endif

#define VALUE_MIN INTPTR_MIN

typedef int from_t;
typedef from_t (*funptr_t)(struct engine *, int);
/*
 * Direct-call type descriptor (ffi_sig) for simple unsafe C functions:
 *   ffi_sig[0]        = return type
 *   ffi_sig[1..arity] = argument types (0..arity-1)
 * Type codes:
 *   'd'  double                (D_DBL)
 *   'f'  float                 (D_FLT32)
 *   'i'  int                   (32-bit signed, boxed as D_INT)
 *   'u'  unsigned int          (32-bit unsigned, boxed as D_INT)
 *   'I'  intptr_t / uintptr_t  (word-sized, boxed as D_INT)
 *   'L'  int64_t / uint64_t    (64-bit, boxed as D_INT64)
 *   'p'  void *                (D_PTR)
 *   'v'  void                  (return type only: ())
 * NULL ffi_sig / ffi_cfunc means use the general ffi_fun adapter.
 */
struct ffi_entry {
  const char *ffi_name;
  int         ffi_arity;
  funptr_t    ffi_fun;
  const char *ffi_sig;
  HsFunPtr    ffi_cfunc;
};
extern const struct ffi_entry *xffi_table;

struct ffe_entry {
  const char  *ffe_name;
  struct node *ffe_value;
};
extern struct ffe_entry *xffe_table;

from_t mhs_from_Double(struct engine *, intptr_t, int, flt64_t);
from_t mhs_from_Float(struct engine *, intptr_t, int, flt32_t);
from_t mhs_from_Int(struct engine *, intptr_t, int, intptr_t);
from_t mhs_from_Bool(struct engine *, intptr_t, int, intptr_t);
from_t mhs_from_Int64(struct engine *, intptr_t, int, int64_t);
from_t mhs_from_Word(struct engine *, intptr_t, int, uintptr_t);
from_t mhs_from_Word8(struct engine *, intptr_t, int, uintptr_t);
from_t mhs_from_Word64(struct engine *, intptr_t, int, uint64_t);
from_t mhs_from_Ptr(struct engine *, intptr_t, int, void *);
from_t mhs_from_FunPtr(struct engine *, intptr_t, int, HsFunPtr);
from_t mhs_from_CChar(struct engine *, intptr_t, int, char);
from_t mhs_from_CSChar(struct engine *, intptr_t, int, signed char);
from_t mhs_from_CUChar(struct engine *, intptr_t, int, unsigned char);
from_t mhs_from_CShort(struct engine *, intptr_t, int, short);
from_t mhs_from_CUShort(struct engine *, intptr_t, int, unsigned short);
from_t mhs_from_CInt(struct engine *, intptr_t, int, int);
from_t mhs_from_CUInt(struct engine *, intptr_t, int, unsigned int);
from_t mhs_from_CLong(struct engine *, intptr_t, int, long);
from_t mhs_from_CULong(struct engine *, intptr_t, int, unsigned long);
from_t mhs_from_CLLong(struct engine *, intptr_t, int, long long);
from_t mhs_from_CULLong(struct engine *, intptr_t, int, unsigned long long);
from_t mhs_from_CSize(struct engine *, intptr_t, int, size_t);
from_t mhs_from_CTime(struct engine *, intptr_t, int, time_t); /* XXX wrong */
// not on MacOS void mhs_from_CSSize(intptr_t, int, ssize_t);
from_t mhs_from_CIntPtr(struct engine *, intptr_t, int, intptr_t);
from_t mhs_from_CUIntPtr(struct engine *, intptr_t, int, uintptr_t);
from_t mhs_from_Unit(struct engine *, intptr_t, int);
#if defined(__EMSCRIPTEN__)
from_t mhs_from_JSVal(struct engine *, intptr_t, int, int);
#endif

flt64_t            mhs_to_Double(struct engine *, intptr_t, int);
flt32_t            mhs_to_Float(struct engine *, intptr_t, int);
intptr_t           mhs_to_Int(struct engine *, intptr_t, int);
intptr_t           mhs_to_Bool(struct engine *, intptr_t, int);
int64_t            mhs_to_Int64(struct engine *, intptr_t, int);
uintptr_t          mhs_to_Word(struct engine *, intptr_t, int);
uint8_t            mhs_to_Word8(struct engine *, intptr_t, int);
uint64_t           mhs_to_Word64(struct engine *, intptr_t, int);
void*              mhs_to_Ptr(struct engine *, intptr_t, int);
HsFunPtr           mhs_to_FunPtr(struct engine *, intptr_t, int);
char               mhs_to_CChar(struct engine *, intptr_t, int);
signed char        mhs_to_CSChar(struct engine *, intptr_t, int);
unsigned char      mhs_to_CUChar(struct engine *, intptr_t, int);
short              mhs_to_CShort(struct engine *, intptr_t, int);
unsigned short     mhs_to_CUShort(struct engine *, intptr_t, int);
int                mhs_to_CInt(struct engine *, intptr_t, int);
unsigned int       mhs_to_CUInt(struct engine *, intptr_t, int);
long               mhs_to_CLong(struct engine *, intptr_t, int);
unsigned long      mhs_to_CULong(struct engine *, intptr_t, int);
long long          mhs_to_CLLong(struct engine *, intptr_t, int);
unsigned long long mhs_to_CULLong(struct engine *, intptr_t, int);
size_t             mhs_to_CSize(struct engine *, intptr_t, int);
time_t             mhs_to_CTime(struct engine *, intptr_t, int); /* XXX wrong */
// ssize_t            mhs_to_CSSize(struct engine *, intptr_t, int);
intptr_t           mhs_to_CIntPtr(struct engine *, intptr_t, int);
uintptr_t          mhs_to_CUIntPtr(struct engine *, intptr_t, int);
#if defined(__EMSCRIPTEN__)
uintptr_t          mhs_to_HsStablePtr(struct engine *, intptr_t, int);
int                mhs_to_JSVal(struct engine *, intptr_t, int);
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

struct engine *ffe_engine(void);
void       ffe_push(struct engine *, struct node *);
void       ffe_pop(struct engine *);
stackptr_t ffe_alloc(struct engine *);
void       ffe_apply(struct engine *);
stackptr_t ffe_eval(struct engine *);
stackptr_t ffe_exec(struct engine *);
void       gc_check(struct engine *, size_t);

void *     apply_sp(uvalue_t, void *);
value_t    wantOverflow(void);
int        mhs_fetch_url(const char *url, const char *dest);
void       free_bytes(void *p, size_t s);
void *     add_closeable(void *p);
void       closeb_inner(void *p);

/*
 * Foreign imports of C functions.
 * For each import, static or "dynamic", MicroHs.FFI generates one use of a macro,
 * which defines the function that the FFI table has for the import:
 *   FFIUNSAFECALL(mhs_f, n, R, cfun(FFIUNSAFEARG(T0, 0), ..., FFIUNSAFEARG(Tk, k)))
 *   FFISAFECALL(mhsthr_f, n, R, cfun(FFISAFEARG(T0, 0), ..., FFISAFEARG(Tk, k)),
 *               FFISAFEPUT(T0, 0) ... FFISAFEPUT(Tk, k))
 * n is the number of arguments, R the type of the result (Unit when there is none),
 * and Ti the type of argument i.  A type is written as in the names mhs_to_T and
 * mhs_from_T: Int, Int64, Word, Word64, Double, Float, Ptr or FunPtr.
 * The fourth argument is the call, where FFI...ARG(Ti, i) is the value of argument i.
 * An import that is not marked unsafe can be called on another OS thread, see
 * WANT_THREADS below; FFISAFEPUT(Ti, i) is for getting argument i there.
 * In the macros s is the argument of the function that is defined.
 */

/* Return the C value e to Haskell, as the result of an import with n arguments. */
#define MHS_FFI_RETURN_Unit(n, e)    e; return mhs_from_Unit(eng, s, n)
#define MHS_FFI_RETURN_Int(n, e)     return mhs_from_Int(eng, s, n, e)
#define MHS_FFI_RETURN_Int64(n, e)   return mhs_from_Int64(eng, s, n, e)
#define MHS_FFI_RETURN_Word(n, e)    return mhs_from_Word(eng, s, n, e)
#define MHS_FFI_RETURN_Word64(n, e)  return mhs_from_Word64(eng, s, n, e)
#define MHS_FFI_RETURN_Double(n, e)  return mhs_from_Double(eng, s, n, e)
#define MHS_FFI_RETURN_Float(n, e)   return mhs_from_Float(eng, s, n, e)
#define MHS_FFI_RETURN_Ptr(n, e)     return mhs_from_Ptr(eng, s, n, e)
#define MHS_FFI_RETURN_FunPtr(n, e)  return mhs_from_FunPtr(eng, s, n, e)

#define FFIUNSAFEARG(T, i) mhs_to_##T(eng, s, i)
#define FFIUNSAFECALL(name, n, R, call) \
  from_t name(struct engine *eng, int s) { MHS_FFI_RETURN_##R(n, call); }

/*
 * C values passed between the evaluator OS thread and other OS threads (for
 * safe foreign imports and foreign export callbacks).  Every member fills a
 * slot, so two calls have the same arguments exactly when their slots have the
 * same bytes.  A pointer is kept as a uintptr_t in u, a float in d, and any
 * integer in i or u.
 */
union mhs_ffi_val {
  int64_t  i;
  uint64_t u;
  flt64_t  d;
};

/* Store the C value e of each type in the slot v, and get it back. */
#define MHS_FFI_PUT_Unit(v, e)    (e)
#define MHS_FFI_PUT_Bool(v, e)    ((v).i = ((e) ? 1 : 0))
#define MHS_FFI_PUT_Int(v, e)     ((v).i = (e))
#define MHS_FFI_PUT_Int64(v, e)   ((v).i = (e))
#define MHS_FFI_PUT_Word(v, e)    ((v).u = (e))
#define MHS_FFI_PUT_Word64(v, e)  ((v).u = (e))
#define MHS_FFI_PUT_Double(v, e)  ((v).d = (e))
#define MHS_FFI_PUT_Float(v, e)   ((v).d = (e))
#define MHS_FFI_PUT_Ptr(v, e)     ((v).u = (uintptr_t)(e))
#define MHS_FFI_PUT_FunPtr(v, e)  ((v).u = (uintptr_t)(e))

#define MHS_FFI_GET_Unit(v)       (void)0
#define MHS_FFI_GET_Bool(v)       ((int)(v).i)
#define MHS_FFI_GET_Int(v)        ((intptr_t)(v).i)
#define MHS_FFI_GET_Int64(v)      ((v).i)
#define MHS_FFI_GET_Word(v)       ((uintptr_t)(v).u)
#define MHS_FFI_GET_Word64(v)     ((v).u)
#define MHS_FFI_GET_Double(v)     ((v).d)
#define MHS_FFI_GET_Float(v)      ((flt32_t)(v).d)
#define MHS_FFI_GET_Ptr(v)        ((void *)(uintptr_t)(v).u)
#define MHS_FFI_GET_FunPtr(v)     ((HsFunPtr)(uintptr_t)(v).u)

/*
 * Call a foreign export (xffe_table[exp_no]) from C, on either the evaluator
 * OS thread or another OS thread (e.g., a pool thread from a safe import).
 * arg_types has one type-code character per argument (in vals[0..nargs-1]);
 * ret_type is the result type code (stored in vals[nargs] unless 'U').
 */
void       mhs_ffe_call(int exp_no, int is_io, const char *arg_types, char ret_type, union mhs_ffi_val *vals);

#if WANT_THREADS
/*
 * Make a foreign call: run(vals) calls the C function with the arguments
 * vals[0] .. vals[nargs-1], and stores its result (if any) in vals[nargs].
 * The call is made either on this OS thread, or on another one while the Haskell
 * thread waits.  A waiting Haskell thread is rescheduled, so mhs_ffi_call() does
 * not return then; when the call is done the thread executes the import again,
 * and this second mhs_ffi_call() returns with the result.
 */
void       mhs_ffi_call(struct engine *eng, void (*run)(union mhs_ffi_val *), union mhs_ffi_val *vals, int nargs);

/*
 * The function for the import puts the arguments in slots, since only the OS
 * thread that runs Haskell can use mhs_to_T and mhs_from_T.  name_run makes the
 * call with the arguments in the slots, and stores the result in the next slot.
 */
#define FFISAFEARG(T, i) MHS_FFI_GET_##T(_a[i])
#define FFISAFEPUT(T, i) MHS_FFI_PUT_##T(_a[i], mhs_to_##T(eng, s, i));
#define FFISAFECALL(name, n, R, call, puts) \
  static void name##_run(union mhs_ffi_val *_a) { MHS_FFI_PUT_##R(_a[n], call); } \
  from_t name(struct engine *eng, int s) { \
    union mhs_ffi_val _a[(n) + 1]; \
    puts \
    mhs_ffi_call(eng, name##_run, _a, n); \
    MHS_FFI_RETURN_##R(n, MHS_FFI_GET_##R(_a[n])); \
  }

#else  /* WANT_THREADS */

/* A safe import is called as an unsafe one. */
#define FFISAFEARG(T, i) mhs_to_##T(eng, s, i)
#define FFISAFEPUT(T, i)
#define FFISAFECALL(name, n, R, call, puts) \
  from_t name(struct engine *eng, int s) { MHS_FFI_RETURN_##R(n, call); }

#endif  /* WANT_THREADS */
