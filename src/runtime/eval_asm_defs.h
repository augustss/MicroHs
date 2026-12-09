/* Shared constants for assembly evaluator (eval_asm.S / eval_arm64.S, etc.).
 *
 * WARNING: Every constant, enum tag value, bit layout, and struct offset in
 * this file MUST be kept strictly in sync with src/runtime/eval.c!
 * When HAS_ASM=1, _Static_assert checks in eval.c verify these values at
 * compile time, but when editing eval.c on a non-ASM build you must update
 * this file (and the corresponding assembly) manually.
 */
#ifndef EVAL_ASM_DEFS_H
#define EVAL_ASM_DEFS_H

/* Single source of truth for enabling the assembly evaluator (eval_asm.S).
 * Must be included after config.h in both eval.c and eval_asm.S so they agree.
 * HAS_ASM is 1 only when WANT_ASM=1 and the standard build config holds:
 *   BUMP_ALLOC=1, STACKOVL=1, WANT_OVERFLOW=0, EXTRASANITY=0,
 *   no sanitizers, and a supported architecture (currently __aarch64__).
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

#if WANT_ASM && BUMP_ALLOC && STACKOVL && !WANT_OVERFLOW && !EXTRASANITY && \
    !ASM_HAVE_SANITIZER && !defined(__EMSCRIPTEN__) && !defined(__TCC__) && \
    !defined(_MSC_VER) && defined(__aarch64__)
#define HAS_ASM 1
#else
#define HAS_ASM 0
#endif

/* Node tag encoding */
#define ASM_PTR_TAG_BITS       2
#define ASM_PTR_TAG_TAG        2
#define ASM_PTR_TAG_DATA       3
#define ASM_PTR_TAG_TAG_BITS   11
#define ASM_PTR_TAG_NCON_BITS  11
#define ASM_PTR_TAG_NARG_BITS  8
#define ASM_CONSTR_NCON_SHIFT  (ASM_PTR_TAG_BITS + ASM_PTR_TAG_TAG_BITS)       /* 13 */
#define ASM_CONSTR_NARG_SHIFT  (ASM_CONSTR_NCON_SHIFT + ASM_PTR_TAG_NCON_BITS) /* 24 */
/* Keeps virtual tag (bits 0..12) and field count nn (bits 24..31),
 * masking out constructor number k (bits 13..23). */
#define ASM_CONSTR_MASK        0xff001fff

#define ASM_MK_TAG(t)      (((t) << ASM_PTR_TAG_BITS) | ASM_PTR_TAG_TAG)
#define ASM_MK_DATA_TAG(t) (((t) << ASM_PTR_TAG_BITS) | ASM_PTR_TAG_DATA)

/* enum node_tag values handled inside evala (must stay contiguous 0..82) */
#define TAG_D_NONE             0
#define TAG_X_AP               1
#define TAG_D_IND              2
#define TAG_D_INT              3
#define TAG_D_INT64            4
#define TAG_D_DBL              5
#define TAG_D_FLT32            6
#define TAG_D_PTR              7
#define TAG_D_FUNPTR           8
#define TAG_D_FORPTR           9
#define TAG_D_ARR              10
#define TAG_D_THID             11
#define TAG_D_MVAR             12
#define TAG_D_WEAK             13
#define TAG_D_IO_CCALL         14
#define TAG_D_BADDYN           15
#define TAG_D_TICK             16
#define TAG_D_JIT              17
#define TAG_V_CONSTR           18
#define TAG_V_TAG              19
#define TAG_V_CASED            20
#define TAG_V_LOOKD            21
#define TAG_V_CASES            22
#define TAG_V_LOOKS            23
#define TAG_T_FIRST_REAL_TAG   24
#define TAG_T_S                25
#define TAG_T_K                26
#define TAG_T_I                27
#define TAG_T_B                28
#define TAG_T_C                29
#define TAG_T_A                30
#define TAG_T_Y                31
#define TAG_T_SS               32
#define TAG_T_BB               33
#define TAG_T_CC               34
#define TAG_T_P                35
#define TAG_T_R                36
#define TAG_T_O                37
#define TAG_T_U                38
#define TAG_T_Z                39
#define TAG_T_K2               40
#define TAG_T_K3               41
#define TAG_T_K4               42
#define TAG_T_CCB              43
#define TAG_T_ADD              44
#define TAG_T_SUB              45
#define TAG_T_MUL              46
#define TAG_T_QUOT             47
#define TAG_T_REM              48
#define TAG_T_SUBR             49
#define TAG_T_UADD             50
#define TAG_T_USUB             51
#define TAG_T_UMUL             52
#define TAG_T_UQUOT            53
#define TAG_T_UREM             54
#define TAG_T_USUBR            55
#define TAG_T_AND              56
#define TAG_T_OR               57
#define TAG_T_XOR              58
#define TAG_T_SHL              59
#define TAG_T_SHR              60
#define TAG_T_ASHR             61
#define TAG_T_EQ               62
#define TAG_T_NE               63
#define TAG_T_LT               64
#define TAG_T_LE               65
#define TAG_T_GT               66
#define TAG_T_GE               67
#define TAG_T_ULT              68
#define TAG_T_ULE              69
#define TAG_T_UGT              70
#define TAG_T_UGE              71
#define TAG_T_ICMP             72
#define TAG_T_UCMP             73
#define TAG_T_NEG              74
#define TAG_T_UNEG             75
#define TAG_T_INV              76
#define TAG_T_POPCOUNT         77
#define TAG_T_CLZ              78
#define TAG_T_CTZ              79
#define TAG_T_SEQ              80
#define TAG_T_IO_BIND          81
#define TAG_T_IO_THEN          82
#define TAG_T_IO_RETURN        83
#define TAG_T_BSEQ             84
#define TAG_T_BSNE             85
#define TAG_T_BSLT             86
#define TAG_T_BSLE             87
#define TAG_T_BSGT             88
#define TAG_T_BSGE             89
#define TAG_T_BSCMP            90
#define TAG_EVALA_LAST         TAG_T_BSCMP

/* Encoded virtual combinators / data tags */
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

/* Struct layouts (64-bit) */
#define ASM_NODE_SIZE          16
#define ASM_NODE_FUN           0
#define ASM_NODE_ARG           8
#define ASM_CASE_ARITY_SIZE    24
#define ASM_CASE_ARITY_M       0
#define ASM_CASE_ARITY_TAGS    16
#define ASM_FORPTR_FINALIZER   8
#define ASM_FORPTR_BS_SIZE     16
#define ASM_FORPTR_BS_ARRAY    32
#define ASM_FINAL_FPTYPE       44
#define ASM_FP_BSTR            1
#define ASM_JIT_DESC_CODE      0
#define ASM_JIT_DESC_ARITY     32
#define ASM_JIT_DESC_AUX       48
#define ASM_JIT_DESC_AUX1      56
#define ASM_JIT_DESC_AUX2      60
#define ASM_JIT_DESC_AUX3      62
#define ASM_JIT_DESC_REFS      64

/* enum rts_exn values */
#define ASM_EXN_DIVIDEBYZERO   4
#define ASM_EXN_OVERFLOW       7

/* enum prim_next values */
#define ASM_PRIM_TOP           0
#define ASM_PRIM_RET           1

/* Bump allocator constants */
#define ASM_BUMP_MAX_WORDS     16
#define ASM_BITS_PER_WORD      64

#endif /* EVAL_ASM_DEFS_H */
