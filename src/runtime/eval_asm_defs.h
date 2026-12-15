/* Shared constants for assembly evaluators (eval_asm.S / eval_arm64.S, etc.).
 *
 * Architecture-specific struct offsets, sizes, and enum tag values live in
 * checked-in per-architecture headers (e.g. eval_asm_defs_arm64.h), generated
 * by src/runtime/gen_asm_defs.c.  They are NOT regenerated during normal builds.
 *
 * WARNING: Whenever struct layouts, enum node_tag values, or pointer tag
 * encodings in src/runtime/eval.c change, regenerate the per-architecture
 * header with `make gen-asm-defs` (on each supported architecture).
 * When HAS_ASM=1, _Static_assert checks in eval.c verify these values at
 * compile time.
 */
#ifndef EVAL_ASM_DEFS_H
#define EVAL_ASM_DEFS_H

/* Single source of truth for enabling the assembly evaluator (eval_asm.S).
 * Must be included after config.h in both eval.c and eval_asm.S so they agree.
 * HAS_ASM is 1 only when WANT_ASM=1 and the standard build config holds:
 *   BUMP_ALLOC=1, STACKOVL=1, WANT_OVERFLOW=0, EXTRASANITY=0, WANT_PROFILE=0,
 *   no sanitizers, and a supported architecture (__aarch64__ or System V __x86_64__).
 */
#if !defined(WANT_ASM)
#define WANT_ASM 0
#endif
#if !defined(BUMP_ALLOC)
#define BUMP_ALLOC 1
#endif
#if !defined(STACKOVL)
#define STACKOVL 0
#endif
#if !defined(WANT_OVERFLOW)
#define WANT_OVERFLOW 0
#endif
#if !defined(EXTRASANITY)
#define EXTRASANITY 0
#endif
#if !defined(WANT_PROFILE)
#define WANT_PROFILE 0
#endif
#if defined(__SANITIZE_ADDRESS__)
#define ASM_HAVE_SANITIZER 1
#elif defined(__has_feature)
#if __has_feature(address_sanitizer) || __has_feature(undefined_behavior_sanitizer)
#define ASM_HAVE_SANITIZER 1
#endif
#endif
#if !defined(ASM_HAVE_SANITIZER)
#define ASM_HAVE_SANITIZER 0
#endif

#if WANT_ASM && BUMP_ALLOC && STACKOVL && !WANT_OVERFLOW && !EXTRASANITY && !WANT_PROFILE && \
    !ASM_HAVE_SANITIZER && !defined(__EMSCRIPTEN__) && !defined(__TCC__) && \
    !defined(_MSC_VER) && (defined(__aarch64__) || (defined(__x86_64__) && !defined(_WIN32)))
#define HAS_ASM 1
#else
#define HAS_ASM 0
#endif

#if HAS_ASM

#if defined(__aarch64__)
#include "eval_asm_defs_arm64.h"
#elif defined(__x86_64__) && !defined(_WIN32)
#include "eval_asm_defs_x86_64.h"
#else
#error "HAS_ASM=1 on unsupported architecture: missing eval_asm_defs_<arch>.h"
#endif

/* Derived pointer-tag shifts, masks, and encoded combinator / data tags */
#define ASM_CONSTR_NCON_SHIFT  (ASM_PTR_TAG_BITS + ASM_PTR_TAG_TAG_BITS)       /* 13 */
#define ASM_CONSTR_NARG_SHIFT  (ASM_CONSTR_NCON_SHIFT + ASM_PTR_TAG_NCON_BITS) /* 24 */
/* Keeps virtual tag (bits 0..12) and field count nn (bits 24..31),
 * masking out constructor number k (bits 13..23). */
#define ASM_CONSTR_MASK        0xff001fff

#define ASM_MK_TAG(t)          (((t) << ASM_PTR_TAG_BITS) | ASM_PTR_TAG_TAG)
#define ASM_MK_DATA_TAG(t)     (((t) << ASM_PTR_TAG_BITS) | ASM_PTR_TAG_DATA)

#define DATA_TAG_IND           ASM_MK_DATA_TAG(TAG_D_IND)
#define DATA_TAG_INT           ASM_MK_DATA_TAG(TAG_D_INT)
#define DATA_TAG_FORPTR        ASM_MK_DATA_TAG(TAG_D_FORPTR)
#define DATA_TAG_JIT           ASM_MK_DATA_TAG(TAG_D_JIT)
#define COMB_CONSTR0           ASM_MK_TAG(TAG_V_CONSTR)
#define COMB_K                 ASM_MK_TAG(TAG_T_K)
#define COMB_B                 ASM_MK_TAG(TAG_T_B)
#define COMB_C                 ASM_MK_TAG(TAG_T_C)
#define COMB_K2                ASM_MK_TAG(TAG_T_K2)
#define COMB_K3                ASM_MK_TAG(TAG_T_K3)
#define COMB_IOBIND            ASM_MK_TAG(TAG_T_IO_BIND)

#endif /* HAS_ASM */

#endif /* EVAL_ASM_DEFS_H */
