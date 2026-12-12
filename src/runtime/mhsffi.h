#pragma once

#include "config.h"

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
typedef void (*HsFunPtr)(void);

#define VALUE_MIN INTPTR_MIN

typedef int from_t;
typedef from_t (*funptr_t)(struct engine *, int);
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
