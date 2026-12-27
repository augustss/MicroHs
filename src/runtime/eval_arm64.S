/* Copyright 2023,2024,2025,2026 Lennart Augustsson
 * See LICENSE file for full license.
 *
 * ARM64 assembly evaluator (L_evala) and C-ABI wrapper (evali).
 * Enabled only for the standard build configuration:
 *   BUMP_ALLOC=1, STACKOVL=1, WANT_OVERFLOW=0, EXTRASANITY=0, MAXSTACKDEPTH=0.
 * See doc/JIT.md for the calling convention and design.
 */
#ifndef EVAL_ASM_DEFS_H
#include "config.h"
#include "eval_asm_defs.h"
#endif

#if HAS_ASM && defined(__aarch64__)

/* Platform-specific symbol & address-loading macros (Mach-O vs ELF) */
#if defined(__APPLE__)
#define SYM(name)           _##name
.macro LOAD_ADDR reg, sym
    adrp \reg, \sym@PAGE
    add  \reg, \reg, \sym@PAGEOFF
.endm
#define RODATA_SECTION      .section __TEXT,__const
.macro FUNC_START name
    .text
    .p2align 4
    .globl SYM(\name)
SYM(\name):
.endm
.macro FUNC_END name
.endm
#else
#define SYM(name)           name
.macro LOAD_ADDR reg, sym
    adrp \reg, \sym
    add  \reg, \reg, :lo12:\sym
.endm
#define RODATA_SECTION      .section .rodata
.macro FUNC_START name
    .text
    .p2align 4
    .globl SYM(\name)
    .type SYM(\name), %function
SYM(\name):
.endm
.macro FUNC_END name
    .size SYM(\name), .-SYM(\name)
.endm
#endif

/* =========================================================================
 * Pinned "global" registers (all callee-saved in AAPCS64, never touch x18)
 * ========================================================================= */
#define rn            x0    /* current NODEPTR (entry arg & return value) */
#define rn_w          w0
#define rstk          x19   /* entry rstack_ptr for current L_evala call */
#define rstack_ptr    x20   /* pointer stack top (grows downward) */
#define rstack_limit  x21   /* pointer stack overflow limit */
#define rglob_slice   x22   /* remaining reduction slice (32-bit in w22) */
#define rglob_slice_w w22
#define rbump_ptr     x23   /* bump allocator cursor */
#define rbump_end     x24   /* bump allocator end */
#define rdispatch     x25   /* base of main 16-bit dispatch offset table */
#define reng          x26   /* struct engine *eng */
#define rdint_tag     x27   /* DATA_TAG_INT = 0xf */
#define rdind_tag     x28   /* DATA_TAG_IND = 0xb */

/* =========================================================================
 * Reusable zero-cost macros
 * ========================================================================= */

/* Flush / reload mutable hot engine fields around C calls (longjmp-safe). */
.macro EV_SAVE
    str  rstack_ptr, [reng, #ASM_ENG_STACK_PTR]
    str  rglob_slice_w, [reng, #ASM_ENG_GLOB_SLICE]
    str  rbump_ptr, [reng, #ASM_ENG_BUMP_PTR]
    str  rbump_end, [reng, #ASM_ENG_BUMP_END]
.endm

.macro EV_LOAD
    ldr  rstack_ptr, [reng, #ASM_ENG_STACK_PTR]
    ldr  rglob_slice_w, [reng, #ASM_ENG_GLOB_SLICE]
    ldr  rbump_ptr, [reng, #ASM_ENG_BUMP_PTR]
    ldr  rbump_end, [reng, #ASM_ENG_BUMP_END]
.endm

/* Require at least k arguments on the stack above rstk, else return WHNF/PAP. */
.macro CHECK k
    sub  x8, rstk, rstack_ptr
    cmp  x8, #(\k * 8)
    b.lt L_evala_ret
.endm

/* Fast-path bump allocation of 1, 2, or 3 cells into x1 / x1,x2 / x1,x2,x3.
 * Slow-path call stubs live out-of-line at the bottom of .text so the fast
 * path has zero taken branches and zero inline cold code. */
.macro ALLOC1 tag
    cmp  rbump_ptr, rbump_end
    b.eq .Lcold_alloc_\tag
    mov  x1, rbump_ptr
    add  rbump_ptr, rbump_ptr, #ASM_NODE_SIZE
.Lret_alloc_\tag:
.endm

.macro ALLOC2 tag
    sub  x8, rbump_end, rbump_ptr
    cmp  x8, #(2 * ASM_NODE_SIZE)
    b.lo .Lcold_alloc_\tag
    mov  x1, rbump_ptr
    add  x2, rbump_ptr, #ASM_NODE_SIZE
    add  rbump_ptr, rbump_ptr, #(2 * ASM_NODE_SIZE)
.Lret_alloc_\tag:
.endm

.macro ALLOC3 tag
    sub  x8, rbump_end, rbump_ptr
    cmp  x8, #(3 * ASM_NODE_SIZE)
    b.lo .Lcold_alloc_\tag
    mov  x1, rbump_ptr
    add  x2, rbump_ptr, #ASM_NODE_SIZE
    add  x3, rbump_ptr, #(2 * ASM_NODE_SIZE)
    add  rbump_ptr, rbump_ptr, #(3 * ASM_NODE_SIZE)
.Lret_alloc_\tag:
.endm

.macro DEF_ALLOC_STUB tag, slowfn
.Lcold_alloc_\tag:
    bl   \slowfn
    b    .Lret_alloc_\tag
.endm

/* Inline L_evala return (2 insns, avoids branching to L_evala_ret). */
/* Write a 2-word heap cell as two 8-byte stores (avoids 16B->8B store-to-load
 * forwarding stalls on Apple Silicon when the cell is immediately read by ldr). */
.macro SETCELL f, a, dst
    str  \f, [\dst]
    str  \a, [\dst, #8]
.endm

.macro EVALA_RET
    ldp  rstk, x30, [sp], #16
    ret
.endm

/* Branch to \fail if \reg is not a virtual V_CONSTR with exactly \nn fields
 * (for \nn = 0, 1, or 2; clobbers w8). */
.macro BRANCH_IF_NOT_CONSTR reg, nn, fail
    and  w8, \reg, #ASM_CONSTR_MASK
.if \nn != 0
    eor  w8, w8, #(\nn << ASM_CONSTR_NARG_SHIFT)
.endif
    cmp  w8, #COMB_CONSTR0
    b.ne \fail
.endm

/* Increment a per-engine 64-bit GCRED counter (clobbers x9). */
.macro INC_COUNTER off
#if GCRED
    ldr  x9, [reng, #\off]
    add  x9, x9, #1
    str  x9, [reng, #\off]
#endif
.endm

/* =========================================================================
 * C-ABI entry point: NODEPTR evali(struct engine *eng, NODEPTR an)
 * ========================================================================= */
FUNC_START evali
    stp  x29, x30, [sp, #-96]!
    mov  x29, sp
    stp  x19, x20, [sp, #16]
    stp  x21, x22, [sp, #32]
    stp  x23, x24, [sp, #48]
    stp  x25, x26, [sp, #64]
    stp  x27, x28, [sp, #80]

    mov  reng, x0
    mov  rn, x1
    EV_LOAD
    ldr  rstack_limit, [reng, #ASM_ENG_STACK_LIMIT]
    LOAD_ADDR rdispatch, L_evala_jt
    mov  rdint_tag, #DATA_TAG_INT
    mov  rdind_tag, #DATA_TAG_IND

    mov  rstk, rstack_ptr
    bl   L_evala

    /* Normalize unwound spine back to a single WHNF NODEPTR for C callers. */
    cmp  rstack_ptr, rstk
    b.eq 1f
    ldur rn, [rstk, #-8]
    mov  rstack_ptr, rstk
1:
    EV_SAVE

    ldp  x27, x28, [sp, #80]
    ldp  x25, x26, [sp, #64]
    ldp  x23, x24, [sp, #48]
    ldp  x21, x22, [sp, #32]
    ldp  x19, x20, [sp, #16]
    ldp  x29, x30, [sp], #96
    ret
FUNC_END evali

/* =========================================================================
 * Assembly-ABI evaluator: L_evala
 *   Entry: rn (x0) = node to evaluate; global registers live.
 *   Exit:  rn (x0) = leftmost fun (basic value cell, V_CONSTR, or PAP head);
 *          rstack_ptr holds any unwound AP spine above caller's rstack_ptr;
 *          rstk preserved.
 * ========================================================================= */
    .p2align 6
L_evala:
    stp  rstk, x30, [sp, #-16]!
    mov  rstk, rstack_ptr

L_evala_top:
    subs rglob_slice_w, rglob_slice_w, #1
    b.le L_evala_yield

L_evala_unwind:
    tbz  rn_w, #1, 1f                  /* real pointer -> unwind AP / data */

L_evala_virt:
    ubfx w1, rn_w, #2, #11             /* virtual tag (>= TAG_V_CONSTR) */
L_evala_dispatch:
    sub  w8, w1, #TAG_V_CONSTR
    cmp  w8, #(TAG_EVALA_LAST - TAG_V_CONSTR)
    b.hi L_evala_primop
    adr  x10, L_evala
    ldrh w11, [rdispatch, x8, lsl #1]
    add  x10, x10, x11
    br   x10

L_evala_ret:
    EVALA_RET

/* Pre-unwound evala entries for V_CASED (avoids re-loading peeked APs):
 *   L_evala_pre2: x0 = f2, x1 = AP1, x2 = AP2 -> PUSH(AP1), PUSH(AP2), eval(f2).
 *   L_evala_pre1: x0 = f1 (virtual), x1 = AP1 -> PUSH(AP1), dispatch(f1). */
L_evala_pre2:
    stp  rstk, x30, [sp, #-16]!
    mov  rstk, rstack_ptr
    sub  x8, rstack_ptr, #8
    cmp  x8, rstack_limit
    b.ls L_evala_stackerr
    str  x1, [rstack_ptr, #-8]!
    str  x2, [rstack_ptr, #-8]!
    b    L_evala_top

L_evala_pre1:
    stp  rstk, x30, [sp, #-16]!
    mov  rstk, rstack_ptr
    cmp  rstack_ptr, rstack_limit
    b.ls L_evala_stackerr
    str  x1, [rstack_ptr, #-8]!
    subs rglob_slice_w, rglob_slice_w, #1
    b.le L_evala_yield
    b    L_evala_virt

1:  ldr  x8, [rn]                      /* f = FUN(n) */
    tbnz w8, #0, L_evala_data            /* !is_AP(f) -> data node */
    cmp  rstack_ptr, rstack_limit      /* STACKOVL */
    b.ls L_evala_stackerr
    str  rn, [rstack_ptr, #-8]!        /* PUSH(n) */
    mov  rn, x8                        /* n = f */
    tbz  w8, #1, 1b                    /* still real pointer -> continue */
    b    L_evala_virt

L_evala_data:
    cmp  x8, rdind_tag                 /* D_IND (2)? */
    b.eq 2f
    cmp  x8, #ASM_MK_DATA_TAG(TAG_D_IO_CCALL) /* < 14 -> D_INT..D_WEAK = WHNF! */
    b.hs 5f
    EVALA_RET
2:  /* Chase and short-circuit D_IND chain */
    mov  x8, rn
3:  ldr  x8, [x8, #8]                  /* x8 = ARG(x8) */
    tbnz w8, #1, 4f                    /* virtual -> stop */
    ldr  x10, [x8]
    cmp  x10, rdind_tag
    b.eq 3b
4:  str  x8, [rn, #8]                  /* short-circuit original IND */
    mov  rn, x8
    tbz  w8, #1, 1b                    /* real pointer -> continue unwind */
    b    L_evala_virt
5:  /* Data node tag >= D_IO_CCALL (14): D_JIT is hottest, followed by compact C_0_2/C_1_2. */
    cmp  x8, #ASM_MK_DATA_TAG(TAG_D_JIT)
    b.hi L_evala_ret                   /* > DATA_TAG_JIT -> compact C_0_2 / C_1_2 WHNF! */
    b.ne 6f
    ldr  x1, [rn, #8]                  /* struct jit_desc * */
    ldr  x2, [x1, #ASM_JIT_DESC_CODE]
    br   x2
6:  lsr  x1, x8, #2
    cmp  w1, #TAG_D_BADDYN
    b.eq L_op_D_BADDYN
    b    L_evala_primop

/* =========================================================================
 * Special data handlers (D_BADDYN)
 * ========================================================================= */
L_op_D_BADDYN:
    EV_SAVE
    ldr  x0, [rn, #8]                  /* CSTR(n) */
    bl   SYM(mhs_err_baddyn)

/* =========================================================================
 * Combinators
 * ========================================================================= */

/* S x y z = x z (y z) */
L_op_T_S:
    CHECK 3
    ALLOC2 T_S
    ldr  x8, [rstack_ptr]
    ldr  x9, [rstack_ptr, #8]          /* TOP(0), TOP(1) */
    ldr  x10, [rstack_ptr, #16]        /* n = TOP(2) */
    add  rstack_ptr, rstack_ptr, #8    /* POP(3 - 2) */
    ldr  rn,  [x8, #8]                 /* x */
    ldr  x11, [x9, #8]                 /* y */
    ldr  x12, [x10, #8]                /* z */
    SETCELL x11, x12, x2                /* p1 = (y z) */
    SETCELL rn, x12, x1                /* p0 = (x z) */
    SETCELL x1, x2, x10               /* n  = (p0 p1) */
    str  x1,  [rstack_ptr]             /* TOP(0) = p0 */
    b    L_evala_top

/* S' x y z w = x (y w) (z w) */
L_op_T_SS:
    CHECK 4
    ALLOC3 T_SS
    ldr  x8, [rstack_ptr]
    ldr  x9, [rstack_ptr, #8]          /* TOP(0), TOP(1) */
    ldr  x10, [rstack_ptr, #16]
    ldr  x11, [rstack_ptr, #24]   /* TOP(2), n = TOP(3) */
    add  rstack_ptr, rstack_ptr, #16   /* POP(4 - 2) */
    ldr  rn,  [x8, #8]                 /* x */
    ldr  x12, [x9, #8]                 /* y */
    ldr  x13, [x10, #8]                /* z */
    ldr  x14, [x11, #8]                /* w */
    SETCELL x12, x14, x2                /* p1 = (y w) */
    SETCELL x13, x14, x3                /* p2 = (z w) */
    SETCELL rn, x2, x1                /* p0 = (x p1) */
    SETCELL x1, x3, x11               /* n  = (p0 p2) */
    str  x1,  [rstack_ptr]             /* TOP(0) = p0 */
    b    L_evala_top

/* K x y = *x */
L_op_T_K:
    CHECK 2
    ldr  x8, [rstack_ptr]
    ldr  x9, [rstack_ptr, #8]
    add  rstack_ptr, rstack_ptr, #16     /* TOP(0), n = TOP(1); POP(2) */
    ldr  rn, [x8, #8]                  /* x */
    SETCELL rdind_tag, rn, x9           /* SETIND(n, x) */
    b    L_evala_top

/* A x y = *y */
L_op_T_A:
    CHECK 2
    ldr  x9, [rstack_ptr, #8]          /* n = TOP(1) */
    add  rstack_ptr, rstack_ptr, #16   /* POP(2) */
    ldr  rn, [x9, #8]                  /* y */
    SETCELL rdind_tag, rn, x9           /* SETIND(n, y) */
    b    L_evala_top

/* U x y = y x */
L_op_T_U:
    CHECK 2
    ldr  x8, [rstack_ptr]
    ldr  x9, [rstack_ptr, #8]          /* TOP(0), n = TOP(1) */
    add  rstack_ptr, rstack_ptr, #8    /* POP(2 - 1) */
    ldr  x10, [x8, #8]                 /* x */
    ldr  rn,  [x9, #8]                 /* y */
    SETCELL rn, x10, x9                /* n = (y x) */
    b    L_evala_top

/* I x = *x */
L_op_T_I:
    CHECK 1
    ldr  x8, [rstack_ptr], #8          /* n = TOP(0); POP(1) */
    ldr  rn, [x8, #8]                  /* x */
    SETCELL rdind_tag, rn, x8           /* SETIND(n, x) */
    b    L_evala_top

/* n@(Y x) = x n */
L_op_T_Y:
    CHECK 1
    ldr  x8, [rstack_ptr]              /* n = TOP(0); POP(1 - 1) */
    ldr  rn, [x8, #8]                  /* x */
    SETCELL rn, x8, x8                  /* n = (x n) */
    b    L_evala_top

/* B x y z = x (y z) */
L_op_T_B:
    CHECK 3
    ALLOC1 T_B
    ldr  x8, [rstack_ptr]
    ldr  x9, [rstack_ptr, #8]          /* TOP(0), TOP(1) */
    ldr  x10, [rstack_ptr, #16]        /* n = TOP(2) */
    add  rstack_ptr, rstack_ptr, #16   /* POP(3 - 1) */
    ldr  rn,  [x8, #8]                 /* x */
    ldr  x11, [x9, #8]                 /* y */
    ldr  x12, [x10, #8]                /* z */
    SETCELL x11, x12, x1                /* p0 = (y z) */
    SETCELL rn, x1, x10               /* n  = (x p0) */
    b    L_evala_top

/* B' x y z w = x y (z w)  |  B' x y = B (x y) */
L_op_T_BB:
    sub  x8, rstk, rstack_ptr
    cmp  x8, #(4 * 8)
    b.lt L_op_T_BB_2
    ALLOC2 T_BB
    ldr  x8, [rstack_ptr]
    ldr  x9, [rstack_ptr, #8]          /* TOP(0), TOP(1) */
    ldr  x10, [rstack_ptr, #16]
    ldr  x11, [rstack_ptr, #24]   /* TOP(2), n = TOP(3) */
    add  rstack_ptr, rstack_ptr, #16   /* POP(4 - 2) */
    ldr  rn,  [x8, #8]                 /* x */
    ldr  x12, [x9, #8]                 /* y */
    ldr  x13, [x10, #8]                /* z */
    ldr  x14, [x11, #8]                /* w */
    SETCELL x13, x14, x2                /* p1 = (z w) */
    SETCELL rn, x12, x1                /* p0 = (x y) */
    mov  w15, #COMB_B
    SETCELL x15, x1, x9                /* TOP(1) = (B p0), share (x y) */
    SETCELL x1, x2, x11               /* n  = (p0 p1) */
    str  x1,  [rstack_ptr]             /* TOP(0) = p0 */
    b    L_evala_top
L_op_T_BB_2:
    cmp  x8, #(2 * 8)
    b.lt L_evala_ret
    ALLOC1 T_BB_2
    INC_COUNTER ASM_ENG_RED_BB
    ldr  x8, [rstack_ptr]
    ldr  x9, [rstack_ptr, #8]          /* TOP(0), n = TOP(1) */
    add  rstack_ptr, rstack_ptr, #8    /* POP(2 - 1) */
    ldr  x10, [x8, #8]                 /* x */
    ldr  x11, [x9, #8]                 /* y */
    SETCELL x10, x11, x1                /* p0 = (x y) */
    mov  rn_w, #COMB_B
    SETCELL rn, x1, x9                /* n = (B p0) */
    b    L_evala_top

/* Z x y z = x y  |  Z x y = K (x y) */
L_op_T_Z:
    sub  x8, rstk, rstack_ptr
    cmp  x8, #(3 * 8)
    b.lt L_op_T_Z_2
    ldr  x8, [rstack_ptr]
    ldr  x9, [rstack_ptr, #8]          /* TOP(0), TOP(1) */
    ldr  x10, [rstack_ptr, #16]        /* n = TOP(2) */
    add  rstack_ptr, rstack_ptr, #16   /* POP(3 - 1) */
    ldr  rn,  [x8, #8]                 /* x */
    ldr  x11, [x9, #8]                 /* y */
    mov  w12, #COMB_K
    SETCELL x12, x10, x9               /* TOP(1) = (K n), share (x y) */
    SETCELL rn, x11, x10               /* n = (x y) */
    b    L_evala_top
L_op_T_Z_2:
    cmp  x8, #(2 * 8)
    b.lt L_evala_ret
    ALLOC1 T_Z_2
    INC_COUNTER ASM_ENG_RED_Z
    ldr  x8, [rstack_ptr]
    ldr  x9, [rstack_ptr, #8]          /* TOP(0), n = TOP(1) */
    add  rstack_ptr, rstack_ptr, #8    /* POP(2 - 1) */
    ldr  x10, [x8, #8]                 /* x */
    ldr  x11, [x9, #8]                 /* y */
    SETCELL x10, x11, x1                /* p0 = (x y) */
    mov  rn_w, #COMB_K
    SETCELL rn, x1, x9                /* n = (K p0) */
    b    L_evala_top

/* C x y z = x z y  (also IO.>>=) */
L_op_T_C:
    CHECK 3
    ALLOC1 T_C
    ldr  x8, [rstack_ptr]
    ldr  x9, [rstack_ptr, #8]          /* TOP(0), TOP(1) */
    ldr  x10, [rstack_ptr, #16]        /* n = TOP(2) */
    add  rstack_ptr, rstack_ptr, #8    /* POP(3 - 2) */
    ldr  rn,  [x8, #8]                 /* x */
    ldr  x11, [x9, #8]                 /* y */
    ldr  x12, [x10, #8]                /* z */
    SETCELL rn, x12, x1                /* p0 = (x z) */
    SETCELL x1, x11, x10               /* n  = (p0 y) */
    str  x1,  [rstack_ptr]             /* TOP(0) = p0 */
    b    L_evala_top

/* C' x y z w = x (y w) z */
L_op_T_CC:
    CHECK 4
    ALLOC2 T_CC
    ldr  x8, [rstack_ptr]
    ldr  x9, [rstack_ptr, #8]          /* TOP(0), TOP(1) */
    ldr  x10, [rstack_ptr, #16]
    ldr  x11, [rstack_ptr, #24]   /* TOP(2), n = TOP(3) */
    add  rstack_ptr, rstack_ptr, #16   /* POP(4 - 2) */
    ldr  rn,  [x8, #8]                 /* x */
    ldr  x12, [x9, #8]                 /* y */
    ldr  x13, [x10, #8]                /* z */
    ldr  x14, [x11, #8]                /* w */
    SETCELL x12, x14, x2                /* p1 = (y w) */
    SETCELL rn, x2, x1                /* p0 = (x p1) */
    SETCELL x1, x13, x11               /* n  = (p0 z) */
    str  x1,  [rstack_ptr]             /* TOP(0) = p0 */
    b    L_evala_top

/* P x y z = z x y  (also IO.return) */
L_op_T_P:
    CHECK 3
    ALLOC1 T_P
    ldr  x8, [rstack_ptr]
    ldr  x9, [rstack_ptr, #8]          /* TOP(0), TOP(1) */
    ldr  x10, [rstack_ptr, #16]        /* n = TOP(2) */
    add  rstack_ptr, rstack_ptr, #8    /* POP(3 - 2) */
    ldr  x11, [x8, #8]                 /* x */
    ldr  x12, [x9, #8]                 /* y */
    ldr  rn,  [x10, #8]                /* z */
    SETCELL rn, x11, x1                /* p0 = (z x) */
    SETCELL x1, x12, x10               /* n  = (p0 y) */
    str  x1,  [rstack_ptr]             /* TOP(0) = p0 */
    b    L_evala_top

/* R x y z = y z x  |  R x y = C y x */
L_op_T_R:
    sub  x8, rstk, rstack_ptr
    cmp  x8, #(3 * 8)
    b.lt L_op_T_R_2
    ALLOC1 T_R
    ldr  x8, [rstack_ptr]
    ldr  x9, [rstack_ptr, #8]          /* TOP(0), TOP(1) */
    ldr  x10, [rstack_ptr, #16]        /* n = TOP(2) */
    add  rstack_ptr, rstack_ptr, #8    /* POP(3 - 2) */
    ldr  x11, [x8, #8]                 /* x */
    ldr  rn,  [x9, #8]                 /* y */
    ldr  x12, [x10, #8]                /* z */
    SETCELL rn, x12, x1                /* p0 = (y z) */
    SETCELL x1, x11, x10               /* n  = (p0 x) */
    str  x1,  [rstack_ptr]             /* TOP(0) = p0 */
    b    L_evala_top
L_op_T_R_2:
    cmp  x8, #(2 * 8)
    b.lt L_evala_ret
    ALLOC1 T_R_2
    INC_COUNTER ASM_ENG_RED_R
    ldr  x8, [rstack_ptr]
    ldr  x9, [rstack_ptr, #8]          /* TOP(0), n = TOP(1); POP(2 - 2) */
    ldr  x10, [x8, #8]                 /* x */
    ldr  x11, [x9, #8]                 /* y */
    mov  rn_w, #COMB_C
    SETCELL rn, x11, x1                /* p0 = (C y) */
    SETCELL x1, x10, x9                /* n  = (p0 x) */
    str  x1,  [rstack_ptr]             /* TOP(0) = p0 */
    b    L_evala_top

/* O x y z w = w x y */
L_op_T_O:
    CHECK 4
    ALLOC1 T_O
    ldr  x8, [rstack_ptr]
    ldr  x9, [rstack_ptr, #8]          /* TOP(0), TOP(1) */
    ldr  x10, [rstack_ptr, #24]        /* n = TOP(3) */
    add  rstack_ptr, rstack_ptr, #16   /* POP(4 - 2) */
    ldr  x11, [x8, #8]                 /* x */
    ldr  x12, [x9, #8]                 /* y */
    ldr  rn,  [x10, #8]                /* w */
    SETCELL rn, x11, x1                /* p0 = (w x) */
    SETCELL x1, x12, x10               /* n  = (p0 y) */
    str  x1,  [rstack_ptr]             /* TOP(0) = p0 */
    b    L_evala_top

/* K2 x y z = *x  |  K2 x y = K x */
L_op_T_K2:
    sub  x8, rstk, rstack_ptr
    cmp  x8, #(3 * 8)
    b.lt L_op_T_K2_2
    ldr  x8, [rstack_ptr]              /* TOP(0) */
    ldr  x9, [rstack_ptr, #16]         /* n = TOP(2) */
    add  rstack_ptr, rstack_ptr, #24   /* POP(3) */
    ldr  rn, [x8, #8]                  /* x */
    SETCELL rdind_tag, rn, x9           /* SETIND(n, x) */
    b    L_evala_top
L_op_T_K2_2:
    cmp  x8, #(2 * 8)
    b.lt L_evala_ret
    INC_COUNTER ASM_ENG_RED_K2
    ldr  x8, [rstack_ptr]
    ldr  x9, [rstack_ptr, #8]          /* TOP(0), n = TOP(1) */
    add  rstack_ptr, rstack_ptr, #8    /* POP(2 - 1) */
    ldr  x10, [x8, #8]                 /* x */
    mov  rn_w, #COMB_K
    SETCELL rn, x10, x9                /* n = (K x) */
    b    L_evala_top

/* K3 x y z w = *x  |  K3 x y = K2 x */
L_op_T_K3:
    sub  x8, rstk, rstack_ptr
    cmp  x8, #(4 * 8)
    b.lt L_op_T_K3_2
    ldr  x8, [rstack_ptr]              /* TOP(0) */
    ldr  x9, [rstack_ptr, #24]         /* n = TOP(3) */
    add  rstack_ptr, rstack_ptr, #32   /* POP(4) */
    ldr  rn, [x8, #8]                  /* x */
    SETCELL rdind_tag, rn, x9
    b    L_evala_top
L_op_T_K3_2:
    cmp  x8, #(2 * 8)
    b.lt L_evala_ret
    INC_COUNTER ASM_ENG_RED_K3
    ldr  x8, [rstack_ptr]
    ldr  x9, [rstack_ptr, #8]
    add  rstack_ptr, rstack_ptr, #8
    ldr  x10, [x8, #8]
    mov  rn_w, #COMB_K2
    SETCELL rn, x10, x9
    b    L_evala_top

/* K4 x y z w v = *x  |  K4 x y = K3 x */
L_op_T_K4:
    sub  x8, rstk, rstack_ptr
    cmp  x8, #(5 * 8)
    b.lt L_op_T_K4_2
    ldr  x8, [rstack_ptr]              /* TOP(0) */
    ldr  x9, [rstack_ptr, #32]         /* n = TOP(4) */
    add  rstack_ptr, rstack_ptr, #40   /* POP(5) */
    ldr  rn, [x8, #8]                  /* x */
    SETCELL rdind_tag, rn, x9
    b    L_evala_top
L_op_T_K4_2:
    cmp  x8, #(2 * 8)
    b.lt L_evala_ret
    INC_COUNTER ASM_ENG_RED_K4
    ldr  x8, [rstack_ptr]
    ldr  x9, [rstack_ptr, #8]
    add  rstack_ptr, rstack_ptr, #8
    ldr  x10, [x8, #8]
    mov  rn_w, #COMB_K3
    SETCELL rn, x10, x9
    b    L_evala_top

/* C'B x y z w = x z (y w)  |  C'B x y z = B (x z) y */
L_op_T_CCB:
    sub  x8, rstk, rstack_ptr
    cmp  x8, #(4 * 8)
    b.lt L_op_T_CCB_3
    ALLOC2 T_CCB
    ldr  x8, [rstack_ptr]
    ldr  x9, [rstack_ptr, #8]          /* TOP(0), TOP(1) */
    ldr  x10, [rstack_ptr, #16]
    ldr  x11, [rstack_ptr, #24]   /* TOP(2), n = TOP(3) */
    add  rstack_ptr, rstack_ptr, #16   /* POP(4 - 2) */
    ldr  rn,  [x8, #8]                 /* x */
    ldr  x12, [x9, #8]                 /* y */
    ldr  x13, [x10, #8]                /* z */
    ldr  x14, [x11, #8]                /* w */
    SETCELL x12, x14, x2                /* p1 = (y w) */
    SETCELL rn, x13, x1                /* p0 = (x z) */
    SETCELL x1, x2, x11               /* n  = (p0 p1) */
    str  x1,  [rstack_ptr]             /* TOP(0) = p0 */
    b    L_evala_top
L_op_T_CCB_3:
    cmp  x8, #(3 * 8)
    b.lt L_evala_ret
    ALLOC2 T_CCB_3
    INC_COUNTER ASM_ENG_RED_CCB
    ldr  x8, [rstack_ptr]
    ldr  x9, [rstack_ptr, #8]          /* TOP(0), TOP(1) */
    ldr  x10, [rstack_ptr, #16]        /* n = TOP(2) */
    add  rstack_ptr, rstack_ptr, #8    /* POP(3 - 2) */
    ldr  x11, [x8, #8]                 /* x */
    ldr  x12, [x9, #8]                 /* y */
    ldr  x13, [x10, #8]                /* z */
    SETCELL x11, x13, x2                /* p1 = (x z) */
    mov  rn_w, #COMB_B
    SETCELL rn, x2, x1                /* p0 = (B p1) */
    SETCELL x1, x12, x10               /* n  = (p0 y) */
    str  x1,  [rstack_ptr]             /* TOP(0) = p0 */
    b    L_evala_top

/* IO.>> x y z = x z (K y) */
L_op_T_IO_THEN:
    CHECK 3
    ALLOC2 T_IO_THEN
    ldr  x8, [rstack_ptr]
    ldr  x9, [rstack_ptr, #8]          /* TOP(0), TOP(1) */
    ldr  x10, [rstack_ptr, #16]        /* n = TOP(2) */
    add  rstack_ptr, rstack_ptr, #8    /* POP(3 - 2) */
    ldr  rn,  [x8, #8]                 /* x */
    ldr  x11, [x9, #8]                 /* y */
    ldr  x12, [x10, #8]                /* z */
    mov  w13, #COMB_K
    SETCELL x13, x11, x2               /* p1 = (K y) */
    SETCELL rn, x12, x1                /* p0 = (x z) */
    SETCELL x1, x2, x10                /* n  = (p0 p1) */
    str  x1,  [rstack_ptr]             /* TOP(0) = p0 */
    b    L_evala_top

/* seq x y = eval(x); *y */
L_op_T_SEQ:
    CHECK 2
    ldr  x8, [rstack_ptr]
    ldr  x9, [rstack_ptr, #8]          /* TOP(0), n = TOP(1) */
    ldr  rn, [x8, #8]                  /* x */
    tbnz rn_w, #1, .Lseq_eval          /* virtual -> evaluate */
    ldr  x10, [rn]
    tbnz w10, #0, .Lseq_data           /* data node -> check if WHNF */
.Lseq_eval:
    stp  rstack_ptr, xzr, [sp, #-16]!  /* save pre-call rstack_ptr */
    bl   L_evala
    ldp  rstack_ptr, xzr, [sp], #16    /* discard any unwound spine from x */
    ldr  x9, [rstack_ptr, #8]          /* reload n = TOP(1) after GC */
.Lseq_done:
    add  rstack_ptr, rstack_ptr, #16   /* POP(2) */
    ldr  rn, [x9, #8]                  /* y */
    SETCELL rdind_tag, rn, x9           /* SETIND(n, y) */
    b    L_evala_top
.Lseq_data:
    cmp  x10, rdind_tag                /* D_IND? must evaluate */
    b.eq .Lseq_eval
    cmp  x10, #ASM_MK_DATA_TAG(TAG_D_IO_CCALL) /* D_INT..D_WEAK = WHNF */
    b.lo .Lseq_done
    b    .Lseq_eval

/* =========================================================================
 * Constructor compaction (V_CONSTR): compact saturated C_0_2 / C_1_2 in place
 * ========================================================================= */
L_op_V_CONSTR:
    lsr  w8, rn_w, #14                 /* k>>1 in bits 0..9, nn in bits 10..17 */
    cmp  w8, #0x800                    /* nn == 2 && k <= 1 ? */
    b.ne L_evala_ret
    sub  x9, rstk, rstack_ptr
    cmp  x9, #16                       /* saturated (2 args on stack)? */
    b.lt L_evala_ret                   /* PAP (:) or ((:) x) -> return unwound */
    ldr  x9, [rstack_ptr]              /* TOP(0) = AP(C_k_2, e0) */
    ldr  x10, [rstack_ptr, #8]         /* TOP(1) = outer redex AP(..., e1) */
    ldr  x11, [x9, #8]                 /* e0 */
    ldr  x12, [x10, #8]                /* e1 */
    ubfx x8, rn, #13, #1               /* k (0 or 1) */
    orr  x11, x11, #1                  /* e0 | 1 */
    orr  x12, x12, x8                  /* e1 | k */
    SETCELL x11, x12, x10              /* overwrite outer redex with compact C_k_2 */
    add  rstack_ptr, rstack_ptr, #16
    mov  rn, x10                       /* return compact cell ptr */
    EVALA_RET

/* =========================================================================
 * Case analysis (V_CASED, V_CASES) — recursive bl L_evala, no V_LOOKD/V_LOOKS
 * ========================================================================= */
L_op_V_CASED:
    ldr  x8, [reng, #ASM_ENG_CASE_ARITIES] /* eng->case_arities */
    lsr  w10, rn_w, #13                /* table index i */
    add  x10, x10, x10, lsl #1         /* i * 3 */
    lsl  x10, x10, #3                  /* i * 24 (ASM_CASE_ARITY_SIZE) */
    ldrh w9, [x8, x10]                 /* m = case_arities[i].m */
    sub  x10, rstk, rstack_ptr
    cmp  x9, x10, asr #3               /* need STACK_ABOVE(rstk) >= m + 1 */
    b.ge L_evala_ret
    ldr  x10, [rstack_ptr, x9, lsl #3] /* TOP(m) = case redex */
    ldr  rn, [x10, #8]                 /* scrutinee = ARG(TOP(m)) */
    tbnz rn_w, #1, .Lcased_virt        /* virtual -> fast path for nn == 0 */
    /* Fast peek for already-evaluated compact C_k_2, 1-field, or 2-field constructors */
    ldr  x11, [rn]                     /* f1 = FUN(scrut) */
    tbnz w11, #0, .Lcased_data         /* f1 bit0==1 -> compact C_k_2 or D_IND/etc. */
    tbnz w11, #1, .Lcased_f1_virt      /* f1 virtual -> fast path for nn == 1 */
    ldr  x12, [x11]                    /* f2 = FUN(f1) */
    tbnz w12, #0, .Lcased_eval         /* f1 is data (e.g. D_IND), not AP! */
    BRANCH_IF_NOT_CONSTR w12, 2, .Lcased_eval2
    /* Fast path nn == 2: scrut = AP(AP(V_CONSTR(k, 2), e0), e1), no bl L_evala! */
    mov  x11, rn                       /* x11 = scrut (rooted at ARG(TOP(m))) */
    ubfx w12, w12, #ASM_CONSTR_NCON_SHIFT, #ASM_PTR_TAG_NCON_BITS /* x12 = k */
    mov  w13, w9                       /* x13 = m */
    ALLOC1 CASED2                      /* x1 = p0 (L_alloc1_slow preserves x11..x13) */
    ldr  x8, [rstack_ptr, w12, uxtw #3]
    ldr  rn, [x8, #8]                  /* fk */
    ldr  x9, [x11]
    ldr  x10, [x11, #8]                /* f1 = FUN(scrut), e1 = ARG(scrut) */
    ldr  x9, [x9, #8]                  /* e0 = ARG(f1) */
    add  rstack_ptr, rstack_ptr, w13, uxtw #3 /* points at TOP(m) = n */
    ldr  x8, [rstack_ptr]              /* n = case redex (stays at TOP(1)) */
    SETCELL rn, x9, x1                 /* p0 = (fk e0) */
    SETCELL x1, x10, x8                /* n  = (p0 e1) */
    str  x1, [rstack_ptr, #-8]!        /* TOP(0) = p0; total pop = (m + 1) - 2 */
    b    L_evala_top

.Lcased_data:
    cmp  x11, #ASM_MK_DATA_TAG(TAG_D_JIT)
    b.ls .Lcased_eval                  /* D_IND / D_JIT / etc. -> bl L_evala */
    ldr  x12, [rn, #8]                 /* e1 | k */
    and  w12, w12, #1                  /* fidx = k (0 or 1) */
    mov  w13, w9                       /* offset to case redex = m */
.Lcase_compact2_apply:
    /* Shared compact C_k_2 arm dispatch:
     *   rn  = compact cell ptr (rooted at ARG(TOP(w13)))
     *   w12 = fidx (slot index of selected arm)
     *   w13 = slot index of case redex (m for V_CASED, m+1 for V_CASES) */
    mov  x11, rn                       /* preserve across ALLOC1 */
    ALLOC1 COMPACT2                    /* x1 = p0 (L_alloc1_slow preserves x11..x13) */
    ldr  x8, [rstack_ptr, w12, uxtw #3]
    ldr  rn, [x8, #8]                  /* fk */
    ldr  x9, [x11]                     /* e0 | 1 */
    ldr  x10, [x11, #8]                /* e1 | k */
    and  x9, x9, #~1                   /* e0 */
    and  x10, x10, #~1                 /* e1 */
    add  rstack_ptr, rstack_ptr, w13, uxtw #3 /* points at case redex n */
    ldr  x8, [rstack_ptr]              /* n = case redex (stays at TOP(1)) */
    SETCELL rn, x9, x1                 /* p0 = (fk e0) */
    SETCELL x1, x10, x8                /* n  = (p0 e1) */
    str  x1, [rstack_ptr, #-8]!        /* TOP(0) = p0 */
    b    L_evala_top

.Lcased_f1_virt:
    BRANCH_IF_NOT_CONSTR w11, 1, .Lcased_eval1
    /* Fast path nn == 1: scrut = AP(V_CONSTR(k, 1), e0), no bl L_evala! */
    ubfx w12, w11, #ASM_CONSTR_NCON_SHIFT, #ASM_PTR_TAG_NCON_BITS /* k */
    ldr  x11, [rn, #8]                 /* e0 = ARG(scrut) */
    ldr  x8, [rstack_ptr, w12, uxtw #3]
    ldr  rn, [x8, #8]                  /* fk */
    add  rstack_ptr, rstack_ptr, w9, uxtw #3 /* POP(m): TOP(0) = case redex n */
    SETCELL rn, x11, x10               /* n = (fk e0) */
    b    L_evala_top

.Lcased_virt:
    BRANCH_IF_NOT_CONSTR rn_w, 0, .Lcased_eval
    /* Fast path nn == 0: scrut = V_CONSTR(k, 0), no bl L_evala! */
    lsr  w12, rn_w, #ASM_CONSTR_NCON_SHIFT /* k (top 8 bits known 0) */
    add  w13, w9, #1                   /* npop = m + 1 */
    ldr  x8, [rstack_ptr, w12, uxtw #3]
    ldr  rn, [x8, #8]                  /* fk */
    add  rstack_ptr, rstack_ptr, w13, uxtw #3
    SETCELL rdind_tag, rn, x10          /* SETIND(case redex, fk) */
    b    L_evala_top

.Lcased_eval1:
    mov  x1, rn                        /* AP1 = scrut */
    mov  rn, x11                       /* f1 (virtual) */
    stp  x9, xzr, [sp, #-16]!
    bl   L_evala_pre1
    b    .Lcased_after_eval

.Lcased_eval:
    stp  x9, xzr, [sp, #-16]!          /* save m across bl L_evala */
    bl   L_evala
    b    .Lcased_after_eval

.Lcased_eval2:
    mov  x1, rn                        /* AP1 = scrut */
    mov  x2, x11                       /* AP2 = f1 */
    mov  rn, x12                       /* f2 */
    stp  x9, xzr, [sp, #-16]!          /* save m across bl L_evala_pre2 */
    bl   L_evala_pre2

.Lcased_after_eval:
    ldp  x9, xzr, [sp], #16            /* restore m in x9 */
    /* Real ptr -> compact C_0_2 / C_1_2; virtual -> V_CONSTR with spine */
    tbz  rn_w, #1, .Lcased_after_compact2
    ubfx w8, rn_w, #2, #11
    cmp  w8, #TAG_V_CONSTR
    b.ne L_evala_err_constr
    ubfx w10, rn_w, #13, #11           /* k = constructor number */
    lsr  w11, rn_w, #24                /* nn = field count */
    add  w12, w11, w10                 /* fidx = nn + k */
    add  w13, w11, w9                  /* nn + m */
    add  w13, w13, #1                  /* npop = nn + m + 1 */
    b    L_evala_constr_apply

.Lcased_after_compact2:
    ldr  x11, [rn]
    cmp  x11, #ASM_MK_DATA_TAG(TAG_D_JIT)
    b.ls L_evala_err_constr
    ldr  x8, [rstack_ptr, w9, uxtw #3] /* TOP(m) = case redex */
    str  rn, [x8, #8]                  /* root rn in ARG(TOP(m)) across ALLOC1 */
    ldr  x12, [rn, #8]
    and  w12, w12, #1                  /* fidx = k */
    mov  w13, w9                       /* redex offset = m */
    b    .Lcase_compact2_apply

/* Shared constructor-arm dispatch:
 *   w11 = nn (fields on TOP(0)..TOP(nn-1)), w12 = fidx, w13 = npop. */
L_evala_constr_apply:
    cbnz w11, 1f
    /* nn == 0: GOIND(ARG(TOP(fidx))) */
    ldr  x8, [rstack_ptr, w12, uxtw #3]
    ldr  rn, [x8, #8]                  /* fk */
    add  rstack_ptr, rstack_ptr, w13, uxtw #3
    ldur x9, [rstack_ptr, #-8]         /* case redex */
    SETCELL rdind_tag, rn, x9           /* SETIND(n, fk) */
    b    L_evala_top

1:  cmp  w11, #1
    b.ne 2f
    /* nn == 1: GOAP(fk, e0) */
    ldr  x8, [rstack_ptr, w12, uxtw #3]
    ldr  rn, [x8, #8]                  /* fk */
    ldr  x9, [rstack_ptr]              /* TOP(0) */
    ldr  x10, [x9, #8]                 /* e0 */
    add  rstack_ptr, rstack_ptr, w13, uxtw #3
    ldr  x9, [rstack_ptr, #-8]!        /* n = TOP(-1); leave n at TOP(0) */
    SETCELL rn, x10, x9                 /* n = (fk e0) */
    b    L_evala_top

2:  cmp  w11, #2
    b.ne 3f
    /* nn == 2: ALLOC1(p0); GOAP2(p0, fk, e0, e1) */
    ALLOC1 CONSTR2                     /* L_alloc1_slow preserves x11..x13 */
    ldr  x8, [rstack_ptr, w12, uxtw #3]
    ldr  rn, [x8, #8]                  /* fk */
    ldr  x9, [rstack_ptr]
    ldr  x10, [rstack_ptr, #8]         /* TOP(0), TOP(1) */
    ldr  x9,  [x9, #8]                 /* e0 */
    ldr  x10, [x10, #8]                /* e1 */
    add  rstack_ptr, rstack_ptr, w13, uxtw #3
    ldur x8, [rstack_ptr, #-8]         /* n = case redex (stays at TOP(1)) */
    SETCELL rn, x9, x1                 /* p0 = (fk e0) */
    SETCELL x1, x10, x8                 /* n  = (p0 e1) */
    str  x1, [rstack_ptr, #-16]!       /* POP(npop - 2); TOP(0) = p0 */
    b    L_evala_top

3:  /* nn >= 3: build fk e0 .. e{nn-2}, overwrite case redex with (fk' e{nn-1}) */
    sub  w8, w11, #1                   /* count = nn - 1 */
    sub  x9, rbump_end, rbump_ptr
    cmp  x8, x9, asr #4                /* bump_end - bump_ptr < nn - 1 ? */
    b.gt L_constr_alloc_slow
    ldr  x9, [rstack_ptr, w12, uxtw #3]
    ldr  rn, [x9, #8]                  /* fk */
    mov  x10, #0                       /* i = 0 */
4:  ldr  x9, [rstack_ptr, x10, lsl #3] /* TOP(i) */
    ldr  x9, [x9, #8]                  /* ARG(TOP(i)) */
    SETCELL rn, x9, rbump_ptr           /* mk_ap_node(bump_ptr, fk, ei) */
    mov  rn, rbump_ptr
    add  rbump_ptr, rbump_ptr, #ASM_NODE_SIZE
    add  x10, x10, #1
    cmp  w10, w8
    b.lo 4b
5:  ldr  x9, [rstack_ptr, w8, uxtw #3] /* TOP(nn - 1) */
    ldr  x9, [x9, #8]                  /* en = ARG(TOP(nn - 1)) */
    add  rstack_ptr, rstack_ptr, w13, uxtw #3
    ldr  x10, [rstack_ptr, #-8]!       /* n = case redex; leave at TOP(0) */
    SETCELL rn, x9, x10                 /* n = (fk en) */
    b    L_evala_top

L_constr_alloc_slow:
    /* Call C ev_constr_alloc(eng, stack_ptr, bump_ptr, bump_end, fidx, nn) */
    stp  x11, x13, [sp, #-16]!         /* save nn, npop */
    EV_SAVE
    mov  x0, reng
    mov  x1, rstack_ptr
    mov  x2, rbump_ptr
    mov  x3, rbump_end
    mov  w4, w12                       /* fidx */
    mov  w5, w11                       /* nn */
    bl   SYM(ev_constr_alloc)          /* returns fk in x0 (rn) */
    EV_LOAD
    ldp  x11, x13, [sp], #16
    sub  w8, w11, #1
    b    5b

L_op_V_CASES:
    lsr  w8, rn_w, #13                 /* table index i */
    ldr  x9, [reng, #ASM_ENG_CASE_ARITIES]
    add  x10, x8, x8, lsl #1           /* i * 3 */
    lsl  x10, x10, #3                  /* i * 24 (ASM_CASE_ARITY_SIZE) */
    ldrh w9, [x9, x10]                 /* m = case_arities[i].m */
    add  w10, w9, #1                   /* m + 1 */
    sub  x11, rstk, rstack_ptr
    cmp  x10, x11, asr #3              /* need STACK_ABOVE(rstk) >= m + 2 */
    b.ge L_evala_ret
    ldr  x11, [rstack_ptr, x10, lsl #3] /* TOP(m + 1) = case redex */
    ldr  rn, [x11, #8]                 /* scrutinee */
    stp  x8, xzr, [sp, #-16]!          /* save table index i (realloc-safe!) */
    bl   L_evala
    ldp  x8, xzr, [sp], #16            /* restore index i */
    tbz  rn_w, #1, .Lcases_compact2
    ubfx w9, rn_w, #2, #11
    cmp  w9, #TAG_V_CONSTR
    b.ne L_evala_err_constr
    ubfx w10, rn_w, #13, #11           /* k */
    lsr  w11, rn_w, #24                /* nn */
    /* Reload c = &eng->case_arities[i] */
    ldr  x9, [reng, #ASM_ENG_CASE_ARITIES]
    add  x8, x8, x8, lsl #1
    add  x9, x9, x8, lsl #3            /* c = &case_arities[i] */
    ldrh w14, [x9, #ASM_CASE_ARITY_M]  /* hi = c->m */
    ldr  x15, [x9, #ASM_CASE_ARITY_TAGS] /* c->tags */
    add  w13, w11, w14
    add  w13, w13, #2                  /* npop = nn + m + 2 */
    mov  w8, #0                        /* lo = 0 */
1:  cmp  w8, w14                       /* lo >= hi ? */
    b.ge 3f                            /* not found -> default arm */
    add  w9, w8, w14
    lsr  w9, w9, #1                    /* mid = (lo + hi) / 2 */
    ldrh w16, [x15, w9, uxtw #1]       /* ki = c->tags[mid] */
    cmp  w16, w10
    b.eq 2f
    b.lt 4f
    mov  w14, w9                       /* hi = mid */
    b    1b
4:  add  w8, w9, #1                    /* lo = mid + 1 */
    b    1b
2:  add  w12, w11, w9
    add  w12, w12, #1                  /* fidx = nn + 1 + mid */
    b    L_evala_constr_apply
3:  /* Default arm at TOP(nn), takes 0 arguments */
    ldr  x8, [rstack_ptr, w11, uxtw #3]
    ldr  rn, [x8, #8]                  /* fk = ARG(TOP(nn)) */
    add  rstack_ptr, rstack_ptr, w13, uxtw #3
    ldur x9, [rstack_ptr, #-8]         /* case redex */
    SETCELL rdind_tag, rn, x9           /* SETIND(n, fk) */
    b    L_evala_top

.Lcases_compact2:
    ldr  x11, [rn]
    cmp  x11, #ASM_MK_DATA_TAG(TAG_D_JIT)
    b.ls L_evala_err_constr
    ldr  x10, [rn, #8]
    and  w10, w10, #1                  /* k = 0 or 1 */
    ldr  x9, [reng, #ASM_ENG_CASE_ARITIES]
    add  x8, x8, x8, lsl #1
    add  x9, x9, x8, lsl #3            /* c = &case_arities[i] */
    ldrh w14, [x9, #ASM_CASE_ARITY_M]  /* hi = m */
    ldr  x15, [x9, #ASM_CASE_ARITY_TAGS]
    add  w13, w14, #1                  /* redex offset = m + 1 */
    mov  w8, #0                        /* lo = 0 */
5:  cmp  w8, w14
    b.ge 8f                            /* not found -> default arm */
    add  w9, w8, w14
    lsr  w9, w9, #1                    /* mid */
    ldrh w16, [x15, w9, uxtw #1]
    cmp  w16, w10
    b.eq 7f
    b.lt 6f
    mov  w14, w9
    b    5b
6:  add  w8, w9, #1
    b    5b
7:  /* Found at mid: root rn in ARG(TOP(m+1)), fidx = 1 + mid, redex offset = m+1 */
    ldr  x8, [rstack_ptr, w13, uxtw #3]
    str  rn, [x8, #8]
    add  w12, w9, #1
    b    .Lcase_compact2_apply
8:  /* Default arm at TOP(0), npop = m + 2 */
    ldr  x8, [rstack_ptr]
    ldr  rn, [x8, #8]
    add  w13, w13, #1                  /* npop = m + 2 */
    add  rstack_ptr, rstack_ptr, w13, uxtw #3
    ldur x9, [rstack_ptr, #-8]
    SETCELL rdind_tag, rn, x9
    b    L_evala_top

/* =========================================================================
 * Strict binary & unary argument helpers for Int, Int64, Float and Double
 * ========================================================================= */

/* L_eval_<name>, for arguments x and y with data tags xtag and ytag:
 *   Checks 2 args (else jumps directly to L_evala_ret, preserving rn).
 *   Evaluates y = ARG(TOP(1)) then x = ARG(TOP(0)) to data nodes, pops 2.
 *   Returns: x0 = n (redex), x10 = xu, x11 = yu (the raw 64-bit words;
 *   the upper half of a Float is undefined). */
.macro DEF_EVAL_BIN name, xtag, ytag
L_eval_\name:
    sub  x8, rstk, rstack_ptr
    cmp  x8, #(2 * 8)
    b.lt L_evala_ret
    /* Fast path: both operands already evaluated */
    ldr  x13, [rstack_ptr]
    ldr  x12, [rstack_ptr, #8]        /* TOP(0), n = TOP(1) */
    ldr  x11, [x12, #8]                /* y = ARG(TOP(1)) */
    tbnz w11, #1, L_eval_\name\()_slow_y
    ldr  x8, [x11]
    cmp  x8, #ASM_MK_DATA_TAG(\ytag)
    b.ne L_eval_\name\()_slow_y
    ldr  x10, [x13, #8]                /* x = ARG(TOP(0)) */
    tbnz w10, #1, L_eval_\name\()_slow_x
    ldr  x8, [x10]
    cmp  x8, #ASM_MK_DATA_TAG(\xtag)
    b.ne L_eval_\name\()_slow_x
    ldr  x10, [x10, #8]                /* xu */
    ldr  x11, [x11, #8]                /* yu */
    add  rstack_ptr, rstack_ptr, #16   /* POP(2) */
    mov  x0, x12                       /* n */
    ret

L_eval_\name\()_slow_x:
    /* y (x11) is already verified; evaluate only x (x10) */
    ldr  x11, [x11, #8]                /* unbox yu (GC-safe on C stack!) */
    stp  x30, x11, [sp, #-16]!
    mov  rn, x10
    bl   L_evala
    tbnz rn_w, #1, L_evala_err_\name\()0
    ldr  x8, [rn]
    cmp  x8, #ASM_MK_DATA_TAG(\xtag)
    b.ne L_evala_err_\name\()0
    ldr  x10, [rn, #8]                 /* xu */
    ldp  x30, x11, [sp], #16           /* restore op lr, yu */
    ldr  x0, [rstack_ptr, #8]          /* reload redex n (GC-safe!) */
    add  rstack_ptr, rstack_ptr, #16   /* POP(2) */
    ret

L_eval_\name\()_slow_y:
    /* Evaluate second arg y (already in x11), then x = ARG(TOP(0)) */
    str  x30, [sp, #-16]!              /* save op return address (8B, matches ldr below) */
    mov  rn, x11
    bl   L_evala
    tbnz rn_w, #1, L_evala_err_\name\()1
    ldr  x8, [rn]
    cmp  x8, #ASM_MK_DATA_TAG(\ytag)
    b.ne L_evala_err_\name\()1
    ldr  x11, [rn, #8]                 /* unbox yu (GC-safe on C stack!) */
    str  x11, [sp, #8]
    ldr  x13, [rstack_ptr]             /* reload TOP(0) after GC */
    ldr  rn, [x13, #8]                 /* x */
    tbnz rn_w, #1, 3f
    ldr  x8, [rn]
    cmp  x8, #ASM_MK_DATA_TAG(\xtag)
    b.eq 4f
3:  bl   L_evala
    tbnz rn_w, #1, L_evala_err_\name\()0
    ldr  x8, [rn]
    cmp  x8, #ASM_MK_DATA_TAG(\xtag)
    b.ne L_evala_err_\name\()0
4:  ldr  x10, [rn, #8]                 /* unbox xu */
    ldr  x30, [sp]                     /* restore op lr */
    ldr  x11, [sp, #8]                 /* restore yu (matches 8B str above) */
    add  sp, sp, #16
    ldr  x0, [rstack_ptr, #8]          /* reload redex n (GC-safe!) */
    add  rstack_ptr, rstack_ptr, #16   /* POP(2) */
    ret
.endm

/* The same for one argument:
 *   Checks 1 arg (else jumps directly to L_evala_ret).
 *   Evaluates x = ARG(TOP(0)) to a data node, pops 1.
 *   Returns: x0 = n (redex), x10 = xu. */
.macro DEF_EVAL_UN name, xtag
L_eval_\name:
    sub  x8, rstk, rstack_ptr
    cmp  x8, #8
    b.lt L_evala_ret
    ldr  x12, [rstack_ptr]             /* n = TOP(0) */
    ldr  x10, [x12, #8]                /* x = ARG(TOP(0)) */
    tbnz w10, #1, L_eval_\name\()_slow
    ldr  x8, [x10]
    cmp  x8, #ASM_MK_DATA_TAG(\xtag)
    b.ne L_eval_\name\()_slow
    ldr  x10, [x10, #8]                /* xu */
    add  rstack_ptr, rstack_ptr, #8    /* POP(1) */
    mov  x0, x12
    ret

L_eval_\name\()_slow:
    stp  x30, xzr, [sp, #-16]!
    mov  rn, x10
    bl   L_evala
    tbnz rn_w, #1, L_evala_err_\name\()0
    ldr  x8, [rn]
    cmp  x8, #ASM_MK_DATA_TAG(\xtag)
    b.ne L_evala_err_\name\()0
    ldr  x10, [rn, #8]                 /* xu */
    ldp  x30, xzr, [sp], #16
    ldr  x0, [rstack_ptr], #8          /* n = TOP(0); POP(1) */
    ret
.endm

DEF_EVAL_BIN binint,   TAG_D_INT,   TAG_D_INT
DEF_EVAL_UN  unint,    TAG_D_INT
DEF_EVAL_BIN binint64, TAG_D_INT64, TAG_D_INT64
DEF_EVAL_BIN shint64,  TAG_D_INT64, TAG_D_INT      /* the shift count is an Int */
DEF_EVAL_UN  unint64,  TAG_D_INT64
DEF_EVAL_BIN binflt,   TAG_D_FLT32, TAG_D_FLT32
DEF_EVAL_UN  unflt,    TAG_D_FLT32
DEF_EVAL_BIN bindbl,   TAG_D_DBL,   TAG_D_DBL
DEF_EVAL_UN  undbl,    TAG_D_DBL

/* Shared Bool / Ordering return: SETIND(n, combConstr(w10)); return V_CONSTR directly! */
L_evala_gobool:
    mov  w11, #COMB_CONSTR0
    orr  w11, w11, w10, lsl #13        /* 0 -> False/LT, 1 -> True/EQ, 2 -> GT */
    SETCELL rdind_tag, x11, x0          /* SETIND(n, r) */
    mov  rn, x11
    EVALA_RET

/* =========================================================================
 * Strict Int and Int64 binary & unary operations (30 binops + 6 unops each)
 * ========================================================================= */
/* Write a data node with tag ty (TAG_D_...); clobbers x9. */
.macro SETDATA ty, a, dst
.if \ty == TAG_D_INT
    SETCELL rdint_tag, \a, \dst
.else
    mov  x9, #ASM_MK_DATA_TAG(\ty)
    SETCELL x9, \a, \dst
.endif
.endm

.macro DEF_ARITH_OP name, insn, bin, ty
L_op_\name:
    bl   L_eval_\bin
    \insn x10, x10, x11
    SETDATA \ty, x10, x0
    EVALA_RET
.endm

.macro DEF_CMP_OP name, cond, bin
L_op_\name:
    bl   L_eval_\bin
    cmp  x10, x11
    cset w10, \cond
    b    L_evala_gobool
.endm

.macro DEF_UNINT_OP name, insn, un, ty
L_op_\name:
    bl   L_eval_\un
    \insn x10, x10
    SETDATA \ty, x10, x0
    EVALA_RET
.endm

/* All the operations of an integer type: the argument helpers for the binary
 * operations, the shifts, and the unary operations, the data tag of the
 * result, and the suffix of the T_ names. */
.macro DEF_INT_OPS bin, sh, un, ty, sfx
DEF_ARITH_OP T_ADD\sfx, add, \bin, \ty
DEF_ARITH_OP T_SUB\sfx, sub, \bin, \ty
DEF_ARITH_OP T_MUL\sfx, mul, \bin, \ty

L_op_T_SUBR\sfx:
    bl   L_eval_\bin
    sub  x10, x11, x10
    SETDATA \ty, x10, x0
    EVALA_RET

L_op_T_QUOT\sfx:
    bl   L_eval_\bin
    cbz  x11, L_evala_raise_div0
    mov  x8, #-0x8000000000000000
    cmp  x10, x8
    b.ne 1f
    cmn  x11, #1
    b.eq L_evala_raise_ovf
1:  sdiv x10, x10, x11
    SETDATA \ty, x10, x0
    EVALA_RET

L_op_T_REM\sfx:
    bl   L_eval_\bin
    cbz  x11, L_evala_raise_div0
    cmn  x11, #1
    b.eq 1f
    sdiv x8, x10, x11
    msub x10, x8, x11, x10
    SETDATA \ty, x10, x0
    EVALA_RET
1:  SETDATA \ty, xzr, x0
    EVALA_RET

L_op_T_UQUOT\sfx:
    bl   L_eval_\bin
    cbz  x11, L_evala_raise_div0
    udiv x10, x10, x11
    SETDATA \ty, x10, x0
    EVALA_RET

L_op_T_UREM\sfx:
    bl   L_eval_\bin
    cbz  x11, L_evala_raise_div0
    udiv x8, x10, x11
    msub x10, x8, x11, x10
    SETDATA \ty, x10, x0
    EVALA_RET

DEF_ARITH_OP T_AND\sfx, and, \bin, \ty
DEF_ARITH_OP T_OR\sfx, orr, \bin, \ty
DEF_ARITH_OP T_XOR\sfx, eor, \bin, \ty
DEF_ARITH_OP T_SHL\sfx, lsl, \sh, \ty
DEF_ARITH_OP T_SHR\sfx, lsr, \sh, \ty
DEF_ARITH_OP T_ASHR\sfx, asr, \sh, \ty

DEF_CMP_OP T_EQ\sfx, eq, \bin
DEF_CMP_OP T_NE\sfx, ne, \bin
DEF_CMP_OP T_LT\sfx, lt, \bin
DEF_CMP_OP T_LE\sfx, le, \bin
DEF_CMP_OP T_GT\sfx, gt, \bin
DEF_CMP_OP T_GE\sfx, ge, \bin
DEF_CMP_OP T_ULT\sfx, lo, \bin
DEF_CMP_OP T_ULE\sfx, ls, \bin
DEF_CMP_OP T_UGT\sfx, hi, \bin
DEF_CMP_OP T_UGE\sfx, hs, \bin

L_op_T_ICMP\sfx:
    bl   L_eval_\bin
    cmp  x10, x11
    cset w8, gt
    add  w8, w8, #1                    /* 1 if ==, 2 if > */
    csel w10, wzr, w8, lt              /* 0 if <, else w8 */
    b    L_evala_gobool

L_op_T_UCMP\sfx:
    bl   L_eval_\bin
    cmp  x10, x11
    cset w8, hi
    add  w8, w8, #1                    /* 1 if ==, 2 if > */
    csel w10, wzr, w8, lo              /* 0 if <, else w8 */
    b    L_evala_gobool

DEF_UNINT_OP T_NEG\sfx, neg, \un, \ty
DEF_UNINT_OP T_INV\sfx, mvn, \un, \ty

L_op_T_POPCOUNT\sfx:
    bl   L_eval_\un
    fmov d0, x10
    cnt  v0.8b, v0.8b
    addv b0, v0.8b
    fmov x10, d0
    SETCELL rdint_tag, x10, x0
    EVALA_RET

DEF_UNINT_OP T_CLZ\sfx, clz, \un, TAG_D_INT

L_op_T_CTZ\sfx:
    bl   L_eval_\un
    rbit x10, x10
    clz  x10, x10
    SETCELL rdint_tag, x10, x0
    EVALA_RET
.endm

DEF_INT_OPS binint,   binint,  unint,   TAG_D_INT
DEF_INT_OPS binint64, shint64, unint64, TAG_D_INT64, 64

/* =========================================================================
 * Strict Float and Double operations (10 binops + 1 unop each)
 *   r is the register prefix: s for Float, d for Double; w is w or x.
 * ========================================================================= */
.macro DEF_FP_ARITH_OP name, insn, r, w, bin, ty
L_op_\name:
    bl   L_eval_\bin
    fmov \r\()0, \w\()10
    fmov \r\()1, \w\()11
    \insn \r\()0, \r\()0, \r\()1
    fmov \w\()10, \r\()0
    SETDATA \ty, x10, x0
    EVALA_RET
.endm

.macro DEF_FP_CMP_OP name, cond, r, w, bin
L_op_\name:
    bl   L_eval_\bin
    fmov \r\()0, \w\()10
    fmov \r\()1, \w\()11
    fcmp \r\()0, \r\()1
    cset w10, \cond
    b    L_evala_gobool
.endm

/* With a NaN lt and le are true, so < and <= use mi and ls. */
.macro DEF_FP_OPS p, r, w, bin, un, ty
DEF_FP_ARITH_OP T_\p\()ADD, fadd, \r, \w, \bin, \ty
DEF_FP_ARITH_OP T_\p\()SUB, fsub, \r, \w, \bin, \ty
DEF_FP_ARITH_OP T_\p\()MUL, fmul, \r, \w, \bin, \ty
DEF_FP_ARITH_OP T_\p\()DIV, fdiv, \r, \w, \bin, \ty

L_op_T_\p\()NEG:
    bl   L_eval_\un
    fmov \r\()0, \w\()10
    fneg \r\()0, \r\()0
    fmov \w\()10, \r\()0
    SETDATA \ty, x10, x0
    EVALA_RET

DEF_FP_CMP_OP T_\p\()EQ, eq, \r, \w, \bin
DEF_FP_CMP_OP T_\p\()NE, ne, \r, \w, \bin
DEF_FP_CMP_OP T_\p\()LT, mi, \r, \w, \bin
DEF_FP_CMP_OP T_\p\()LE, ls, \r, \w, \bin
DEF_FP_CMP_OP T_\p\()GT, gt, \r, \w, \bin
DEF_FP_CMP_OP T_\p\()GE, ge, \r, \w, \bin
.endm

DEF_FP_OPS F, s, w, binflt, unflt, TAG_D_FLT32
DEF_FP_OPS D, d, x, bindbl, undbl, TAG_D_DBL

/* =========================================================================
 * Strict ByteString comparisons (bs==, bs/=, bs<, bs<=, bs>, bs>=, bscmp)
 * ========================================================================= */

/* L_eval_binbs:
 *   Checks 2 args (else jumps directly to L_evala_ret, preserving rn).
 *   Evaluates y = ARG(TOP(1)) then x = ARG(TOP(0)) to D_FORPTR (FP_BSTR), pops 2.
 *   Returns: x0 = n (redex), x12 = len_x, x13 = len_y, x14 = ptr_x, x15 = ptr_y. */
L_eval_binbs:
    sub  x8, rstk, rstack_ptr
    cmp  x8, #(2 * 8)
    b.lt L_evala_ret
    ldr  x13, [rstack_ptr]             /* TOP(0) */
    ldr  x12, [rstack_ptr, #8]         /* n = TOP(1) */
    ldr  x11, [x12, #8]                /* y = ARG(TOP(1)) */
    tbnz w11, #1, L_eval_binbs_slow_y
    ldr  x8, [x11]
    cmp  x8, #DATA_TAG_FORPTR
    b.ne L_eval_binbs_slow_y
    ldr  x10, [x13, #8]                /* x = ARG(TOP(0)) */
    tbnz w10, #1, L_eval_binbs_slow_x
    ldr  x8, [x10]
    cmp  x8, #DATA_TAG_FORPTR
    b.ne L_eval_binbs_slow_x
    ldr  x10, [x10, #8]                /* fp_x */
    ldr  x11, [x11, #8]                /* fp_y */
    ldr  x8, [x10, #ASM_FORPTR_FINALIZER]
    ldr  w8, [x8, #ASM_FINAL_FPTYPE]
    cmp  w8, #ASM_FP_BSTR
    b.ne L_evala_err_binbs0
    ldr  x8, [x11, #ASM_FORPTR_FINALIZER]
    ldr  w8, [x8, #ASM_FINAL_FPTYPE]
    cmp  w8, #ASM_FP_BSTR
    b.ne L_evala_err_binbs1
    mov  x0, x12                       /* n */
    add  rstack_ptr, rstack_ptr, #16   /* POP(2) */
    ldr  x12, [x10, #ASM_FORPTR_BS_SIZE]
    ldr  x13, [x11, #ASM_FORPTR_BS_SIZE]
    ldr  x14, [x10, #ASM_FORPTR_BS_ARRAY]
    ldr  x15, [x11, #ASM_FORPTR_BS_ARRAY]
    ret

L_eval_binbs_slow_x:
    /* y (x11) is verified D_FORPTR; verify FP_BSTR, save fp_y across bl L_evala(x) */
    ldr  x11, [x11, #8]                /* fp_y (rooted via TOP(1) on rstack_ptr) */
    ldr  x8, [x11, #ASM_FORPTR_FINALIZER]
    ldr  w8, [x8, #ASM_FINAL_FPTYPE]
    cmp  w8, #ASM_FP_BSTR
    b.ne L_evala_err_binbs1
    stp  x30, x11, [sp, #-16]!
    mov  rn, x10                       /* x */
    bl   L_evala
    tbnz rn_w, #1, L_evala_err_binbs0
    ldr  x8, [rn]
    cmp  x8, #DATA_TAG_FORPTR
    b.ne L_evala_err_binbs0
    ldr  x10, [rn, #8]                 /* fp_x */
    ldr  x8, [x10, #ASM_FORPTR_FINALIZER]
    ldr  w8, [x8, #ASM_FINAL_FPTYPE]
    cmp  w8, #ASM_FP_BSTR
    b.ne L_evala_err_binbs0
    ldp  x30, x11, [sp], #16
    ldr  x0, [rstack_ptr, #8]          /* reload redex n (GC-safe) */
    add  rstack_ptr, rstack_ptr, #16   /* POP(2) */
    ldr  x12, [x10, #ASM_FORPTR_BS_SIZE]
    ldr  x13, [x11, #ASM_FORPTR_BS_SIZE]
    ldr  x14, [x10, #ASM_FORPTR_BS_ARRAY]
    ldr  x15, [x11, #ASM_FORPTR_BS_ARRAY]
    ret

L_eval_binbs_slow_y:
    /* Evaluate y (x11), then x = ARG(TOP(0)) */
    str  x30, [sp, #-16]!
    mov  rn, x11
    bl   L_evala
    tbnz rn_w, #1, L_evala_err_binbs1
    ldr  x8, [rn]
    cmp  x8, #DATA_TAG_FORPTR
    b.ne L_evala_err_binbs1
    ldr  x11, [rn, #8]                 /* fp_y (rooted via TOP(1) on rstack_ptr) */
    ldr  x8, [x11, #ASM_FORPTR_FINALIZER]
    ldr  w8, [x8, #ASM_FINAL_FPTYPE]
    cmp  w8, #ASM_FP_BSTR
    b.ne L_evala_err_binbs1
    str  x11, [sp, #8]
    ldr  x13, [rstack_ptr]             /* reload TOP(0) after GC */
    ldr  rn, [x13, #8]                 /* x */
    tbnz rn_w, #1, 3f
    ldr  x8, [rn]
    cmp  x8, #DATA_TAG_FORPTR
    b.eq 4f
3:  bl   L_evala
    tbnz rn_w, #1, L_evala_err_binbs0
    ldr  x8, [rn]
    cmp  x8, #DATA_TAG_FORPTR
    b.ne L_evala_err_binbs0
4:  ldr  x10, [rn, #8]                 /* fp_x */
    ldr  x8, [x10, #ASM_FORPTR_FINALIZER]
    ldr  w8, [x8, #ASM_FINAL_FPTYPE]
    cmp  w8, #ASM_FP_BSTR
    b.ne L_evala_err_binbs0
    ldr  x30, [sp]
    ldr  x11, [sp, #8]
    add  sp, sp, #16
    ldr  x0, [rstack_ptr, #8]          /* reload redex n */
    add  rstack_ptr, rstack_ptr, #16   /* POP(2) */
    ldr  x12, [x10, #ASM_FORPTR_BS_SIZE]
    ldr  x13, [x11, #ASM_FORPTR_BS_SIZE]
    ldr  x14, [x10, #ASM_FORPTR_BS_ARRAY]
    ldr  x15, [x11, #ASM_FORPTR_BS_ARRAY]
    ret

/* bs== and bs/= */
L_op_T_BSNE:
    bl   L_eval_binbs
    mov  w16, #1                       /* invert result */
    b    L_bseq_body

L_op_T_BSEQ:
    bl   L_eval_binbs
    mov  w16, #0
L_bseq_body:
    cmp  x12, x13                      /* len_x == len_y? */
    b.ne .Lbseq_false
    cmp  x14, x15                      /* ptr_x == ptr_y? */
    b.eq .Lbseq_true
    cmp  x12, #8
    b.lo .Lbseq_lt8
    b.eq 2f
1:  ldr  x8, [x14], #8
    ldr  x9, [x15], #8
    cmp  x8, x9
    b.ne .Lbseq_false
    sub  x12, x12, #8
    cmp  x12, #8
    b.hi 1b
2:  sub  x12, x12, #8
    ldr  x8, [x14, x12]
    ldr  x9, [x15, x12]
    cmp  x8, x9
    b.ne .Lbseq_false
.Lbseq_true:
    eor  w10, w16, #1                  /* 1 for BSEQ, 0 for BSNE */
    b    L_evala_gobool
.Lbseq_lt8:
    cmp  x12, #4
    b.lo .Lbseq_lt4
    ldr  w8, [x14]
    ldr  w9, [x15]
    sub  x12, x12, #4
    eor  w8, w8, w9
    ldr  w10, [x14, x12]
    ldr  w11, [x15, x12]
    eor  w10, w10, w11
    orr  w8, w8, w10
    cbz  w8, .Lbseq_true
.Lbseq_false:
    mov  w10, w16                      /* 0 for BSEQ, 1 for BSNE */
    b    L_evala_gobool
.Lbseq_lt4:
    cbz  x12, .Lbseq_true              /* len == 0 */
    sub  x13, x12, #1                  /* len - 1 */
    lsr  x12, x12, #1                  /* len >> 1 */
    ldrb w8, [x14]
    ldrb w9, [x15]
    eor  w8, w8, w9
    ldrb w10, [x14, x12]
    ldrb w11, [x15, x12]
    eor  w10, w10, w11
    orr  w8, w8, w10
    ldrb w10, [x14, x13]
    ldrb w11, [x15, x13]
    eor  w10, w10, w11
    orr  w8, w8, w10
    cbz  w8, .Lbseq_true
    mov  w10, w16
    b    L_evala_gobool

/* Shared lexicographical compare core:
 *   Inputs: x12 = len_x, x13 = len_y, x14 = ptr_x, x15 = ptr_y.
 *   Output: unsigned NZCV flags (lo => LT, eq => EQ, hi => GT). */
L_bscmp_core:
    cmp  x14, x15                      /* ptr_x == ptr_y -> compare lengths */
    b.eq .Lbscmp_len
    cmp  x12, x13
    csel x16, x12, x13, lo             /* min_len = min(len_x, len_y) */
    cmp  x16, #8
    b.lo .Lbscmp_lt8
    b.eq 2f
1:  ldr  x8, [x14], #8
    ldr  x9, [x15], #8
    cmp  x8, x9
    b.ne .Lbscmp_diff8
    sub  x16, x16, #8
    cmp  x16, #8
    b.hi 1b
2:  sub  x16, x16, #8
    ldr  x8, [x14, x16]
    ldr  x9, [x15, x16]
    cmp  x8, x9
    b.ne .Lbscmp_diff8
.Lbscmp_len:
    cmp  x12, x13
    ret
.Lbscmp_diff8:
    rev  x8, x8                        /* byte-swap to big-endian for unsigned cmp */
    rev  x9, x9
    cmp  x8, x9
    ret
.Lbscmp_lt8:
    cmp  x16, #4
    b.lo .Lbscmp_lt4
    ldr  w8, [x14]
    ldr  w9, [x15]
    cmp  w8, w9
    b.ne .Lbscmp_diff4
    sub  x16, x16, #4
    ldr  w8, [x14, x16]
    ldr  w9, [x15, x16]
    cmp  w8, w9
    b.eq .Lbscmp_len
.Lbscmp_diff4:
    rev  w8, w8
    rev  w9, w9
    cmp  w8, w9
    ret
.Lbscmp_lt4:
    cbz  x16, .Lbscmp_len
3:  ldrb w8, [x14], #1
    ldrb w9, [x15], #1
    cmp  w8, w9
    b.ne .Lbscmp_ret
    subs x16, x16, #1
    b.ne 3b
    cmp  x12, x13
.Lbscmp_ret:
    ret

.macro DEF_BSCMP_OP name, cond
L_op_\name:
    bl   L_eval_binbs
    bl   L_bscmp_core
    cset w10, \cond
    b    L_evala_gobool
.endm

DEF_BSCMP_OP T_BSLT, lo
DEF_BSCMP_OP T_BSLE, ls
DEF_BSCMP_OP T_BSGT, hi
DEF_BSCMP_OP T_BSGE, hs

L_op_T_BSCMP:
    bl   L_eval_binbs
    bl   L_bscmp_core
    cset w8, hi
    add  w8, w8, #1                    /* 1 if ==, 2 if > */
    csel w10, wzr, w8, lo              /* 0 if <, else w8 */
    b    L_evala_gobool

/* bs++ and bs++.: the C function overwrites the redex and returns it. */
.macro DEF_BSAPPEND_OP name, fn
L_op_\name:
    bl   L_eval_binbs
    EV_SAVE
    mov  x1, x0                        /* n */
    mov  x0, reng
    mov  x2, x12                       /* len_x */
    mov  x3, x13                       /* len_y */
    mov  x4, x14                       /* ptr_x */
    mov  x5, x15                       /* ptr_y */
    bl   SYM(\fn)
    EV_LOAD
    EVALA_RET
.endm

DEF_BSAPPEND_OP T_BSAPPEND,    evala_bsappend
DEF_BSAPPEND_OP T_BSAPPENDDOT, evala_bsappenddot

/* =========================================================================
 * Cold C-call trampolines & error handlers
 * ========================================================================= */
/* The slice ran out: slice_end(eng, n) takes a sample of n, or yields
 * (rooting n across any GC in yield and returning the updated n in x0). */
L_evala_yield:
    EV_SAVE
    mov  x1, rn
    mov  x0, reng
    bl   SYM(slice_end)
    EV_LOAD
    b    L_evala_unwind

/* The same from the loop of a JIT function, where there is no node to sample. */
L_jit_yield:
    stp  x30, xzr, [sp, #-16]!
    EV_SAVE
    mov  x0, reng
    mov  x1, #0                        /* NIL_NODEPTR */
    bl   SYM(slice_end)
    EV_LOAD
    ldp  x30, xzr, [sp], #16
    ret

/* JIT-to-L_evala entry: links a 48-byte struct jit_frame on the C stack
 * (sharing [rstk, x30] at +0/+8 with L_evala's own frame) and branches
 * straight into L_evala_top so EVALA_RET returns directly to the JIT caller
 * (1 bl/ret pair, no RSB doubling).  The JIT call site unlinks eng->jit_frame_top
 * in 2 instructions right after the call using pinned reng (x26). */
L_jit_evala:
    ldr  x10, [reng, #ASM_ENG_JIT_FRAME_TOP]
    stp  rstk, x30, [sp, #-48]!        /* +0: saved_rstk, +8: jf_ret_pc */
    str  x10, [sp, #16]                /* +16: jf_prev (8B matches unlink ldr) */
    stp  rstack_ptr, rn, [sp, #32]     /* +32: jf_stk,    +40: jf_arg (= c) */
    mov  x10, sp
    str  x10, [reng, #ASM_ENG_JIT_FRAME_TOP]
    mov  rstk, rstack_ptr
    b    L_evala_top

/* Yield from a JIT self-loop: links a 48-byte struct jit_frame with jf_arg = NIL
 * so resched() checkpoints the loop redex and any outer JIT frames. */
L_jit_yield_loop:
    ldr  x10, [reng, #ASM_ENG_JIT_FRAME_TOP]
    stp  rstk, x30, [sp, #-48]!        /* +0: saved_rstk, +8: jf_ret_pc */
    str  x10, [sp, #16]                /* +16: jf_prev (8B matches epilogue ldr) */
    stp  rstack_ptr, xzr, [sp, #32]    /* +32: jf_stk,    +40: jf_arg = NIL */
    mov  x10, sp
    str  x10, [reng, #ASM_ENG_JIT_FRAME_TOP]
    EV_SAVE
    mov  x0, reng
    mov  x1, #0                        /* NIL_NODEPTR */
    bl   SYM(slice_end)
    EV_LOAD
    ldp  rstk, x30, [sp], #16
    ldr  x10, [sp], #32
    str  x10, [reng, #ASM_ENG_JIT_FRAME_TOP]
    ret

/* Shared continuation resume entry for checkpointed JIT frames.
 * Entered from L_evala_data with x0 = knode, x1 = struct jit_desc *kjd. */
    .globl SYM(L_jit_resume)
SYM(L_jit_resume):
    ldr  w8, [x1, #ASM_JIT_DESC_AUX1]  /* max_push */
    sub  x9, rstack_ptr, x8, lsl #3
    cmp  x9, rstack_limit
    b.lo L_evala_stackerr

    ldr  w8, [x1, #ASM_JIT_DESC_ARITY]
    sub  x9, rstk, rstack_ptr
    cmp  x9, x8, lsl #3
    b.lt L_evala_ret

    cmp  w8, #1
    b.eq 1f
    ldr  x9, [rstack_ptr], #8          /* pop AP(knode, c); the spine with the function's arguments stays */
    ldr  rn, [x9, #8]                  /* rn = c */
    b    2f
1:  ldr  x9, [rstack_ptr]              /* peek redex = AP(knode, c) */
    ldr  rn, [x9, #8]                  /* rn = c */
2:  add  x9, x1, #ASM_JIT_DESC_REFS
    ldrh w10, [x1, #ASM_JIT_DESC_AUX2] /* n_slots */
    cbz  w10, 4f
3:  ldr  x11, [x9], #8
    str  x11, [rstack_ptr, #-8]!
    subs w10, w10, #1
    b.ne 3b
4:  ldrh w10, [x1, #ASM_JIT_DESC_AUX3] /* n_cpush */
    cbz  w10, 6f
5:  ldr  x11, [x9], #8                 /* D_INT64 node */
    ldr  x11, [x11, #8]                /* raw 64-bit word */
    stp  x11, xzr, [sp, #-16]!
    subs w10, w10, #1
    b.ne 5b
6:  ldr  x2, [x1, #ASM_JIT_DESC_AUX]   /* resume_pc */
    br   x2

L_evala_primop:
    /* evalprimop(eng=x0, n=x1, tag=w2, stk=x3) -> (pr.n=x0, pr.next=w1) */
    EV_SAVE
    mov  w2, w1
    mov  x1, rn
    mov  x0, reng
    mov  x3, rstk
    bl   SYM(evalprimop)
    EV_LOAD
    cbnz w1, L_evala_ret                 /* PRIM_RET == 1 */
    b    L_evala_top                     /* PRIM_TOP == 0 */

L_evala_stackerr:
    EV_SAVE
    bl   SYM(stackerr)

L_evala_raise_div0:
    EV_SAVE
    mov  x0, reng
    mov  w1, #ASM_EXN_DIVIDEBYZERO
    bl   SYM(raise_rts)

L_evala_raise_ovf:
    EV_SAVE
    mov  x0, reng
    mov  w1, #ASM_EXN_OVERFLOW
    bl   SYM(raise_rts)

L_evala_err_constr:
    EV_SAVE
    LOAD_ADDR x0, .Lstr_case_constr
    bl   SYM(mhs_err)

.macro DEF_ARG_ERR name
L_evala_err_\name:
    EV_SAVE
    LOAD_ADDR x0, .Lstr_\name
    bl   SYM(mhs_err)
.endm

DEF_ARG_ERR binint0
DEF_ARG_ERR binint1
DEF_ARG_ERR unint0
DEF_ARG_ERR binint640
DEF_ARG_ERR binint641
DEF_ARG_ERR shint640
DEF_ARG_ERR shint641
DEF_ARG_ERR unint640
DEF_ARG_ERR binflt0
DEF_ARG_ERR binflt1
DEF_ARG_ERR unflt0
DEF_ARG_ERR bindbl0
DEF_ARG_ERR bindbl1
DEF_ARG_ERR undbl0
DEF_ARG_ERR binbs0
DEF_ARG_ERR binbs1

/* =========================================================================
 * Assembly-ABI bump allocator slow paths & L_bump_refill_asm
 *   L_alloc1_slow -> returns p0 in x14 (preserves x11..x13 for V_CASED/V_CASES!)
 *   L_alloc2_slow -> returns p0 in x14, p1 in x15
 *   L_alloc3_slow -> returns p0 in x14, p1 in x15, p2 in x16
 *   All update rbump_ptr / rbump_end in place; only call C gc_for() if needed.
 * ========================================================================= */

/* Internal helper: call C gc_for(eng, x0).
 * Caller saves x11..x13 if needed. On return rbump_ptr = rbump_end = 0. */
L_gc_for_asm:
    stp  x30, xzr, [sp, #-16]!
    EV_SAVE
    mov  x1, x0
    mov  x0, reng
    bl   SYM(gc_for)
    EV_LOAD
    mov  rbump_ptr, #0
    mov  rbump_end, #0
    ldp  x30, xzr, [sp], #16
    ret

/* L_bump_refill_asm:
 *   Assembly-ABI version of bump_refill_body(eng) (eval.c).
 *   Updates num_free, num_alloc, next_scan_index, free_map[], rbump_ptr, rbump_end.
 *   Clobbers x0..x10 ONLY (preserves x11..x16 and all callee-saved regs!). */
L_bump_refill_asm:
    ldr  x1, [reng, #ASM_ENG_NUM_FREE]        /* x1 = nf */
    cbz  x1, .Lerr_alloc_node
    ldr  x3, [reng, #ASM_ENG_NEXT_SCAN_INDEX]
    lsr  x3, x3, #6                           /* x3 = i = next_scan_index / 64 */
    ldr  x4, [reng, #ASM_ENG_FREE_MAP_NWORDS] /* x4 = nwords */
    ldr  x5, [reng, #ASM_ENG_FREE_MAP]        /* x5 = fmap */
1:  cmp  x3, x4
    b.hs .Lerr_refill_map
    ldr  x6, [x5, x3, lsl #3]          /* x6 = word = fmap[i] */
    cbnz x6, 2f
    add  x3, x3, #1
    b    1b
2:  /* k = CTZ(word) */
    rbit x7, x6
    clz  x7, x7                        /* x7 = k (0..63) */
    lsr  x8, x6, x7
    mvn  x8, x8                        /* inv = ~(word >> k) */
    cbz  x8, 3f
    rbit x9, x8
    clz  x9, x9                        /* run = CTZ(inv) */
    b    4f
3:  mov  x9, #64
    sub  x9, x9, x7                    /* run = 64 - k */
4:  lsl  x8, x3, #6
    add  x8, x8, x7                    /* x8 = pos = i*64 + k */
    ldr  x10, [reng, #ASM_ENG_HEAP_SIZE] /* x10 = h_size */
    add  x4, x8, x9                    /* pos + run */
    cmp  x4, x10
    b.ls 5f
    sub  x9, x10, x8                   /* clamp: run = h_size - pos */
5:  /* mask = (run == 64 ? ~0 : ((1ULL << run) - 1)) << k */
    cmp  x9, #64
    b.eq 6f
    mov  x4, #1
    lsl  x4, x4, x9
    sub  x4, x4, #1
    b    7f
6:  mov  x4, #-1
7:  lsl  x4, x4, x7
    bic  x6, x6, x4
    str  x6, [x5, x3, lsl #3]          /* fmap[i] = word & ~mask */
    /* Extend across consecutive free words if k + run == 64 and plenty of headroom */
    add  x4, x7, x9
    cmp  x4, #64
    b.ne 9f
    cmp  x1, #(2 * (ASM_BUMP_MAX_WORDS + 1) * ASM_BITS_PER_WORD)
    b.lo 9f
    add  x3, x3, #1                    /* j = i + 1 */
    lsr  x10, x10, #6                  /* full_words = h_size / 64 */
    add  x4, x3, #ASM_BUMP_MAX_WORDS   /* j_end = j + BUMP_MAX_WORDS */
    cmp  x4, x10
    csel x4, x10, x4, hi               /* j_end = min(j_end, full_words) */
8:  cmp  x3, x4
    b.hs 9f
    ldr  x6, [x5, x3, lsl #3]          /* fmap[j] */
    cmn  x6, #1                        /* fmap[j] == ~0 ? */
    b.ne 81f
    str  xzr, [x5, x3, lsl #3]         /* fmap[j] = 0 */
    add  x3, x3, #1
    add  x9, x9, #64                   /* run += 64 */
    b    8b
81: /* Merge leading 1-bits of fmap[j] (known != ~0, so ~w2 != 0) */
    tbz  w6, #0, 9f
    mvn  x7, x6
    rbit x7, x7
    clz  x7, x7                        /* r2 = CTZ(~w2), 1..63 */
    mov  x10, #1
    lsl  x10, x10, x7
    sub  x10, x10, #1
    bic  x6, x6, x10
    str  x6, [x5, x3, lsl #3]
    add  x9, x9, x7                    /* run += r2 */
9:  /* Update num_free, num_alloc, next_scan_index, rbump_ptr, rbump_end */
    sub  x1, x1, x9
    str  x1, [reng, #ASM_ENG_NUM_FREE]        /* num_free = nf - run */
    ldr  x6, [reng, #ASM_ENG_NUM_ALLOC]
    add  x6, x6, x9
    str  x6, [reng, #ASM_ENG_NUM_ALLOC]       /* num_alloc += run */
    add  x6, x8, x9
    str  x6, [reng, #ASM_ENG_NEXT_SCAN_INDEX] /* next_scan_index = pos + run */
    ldr  x4, [reng, #ASM_ENG_CELLS]
    add  rbump_ptr, x4, x8, lsl #4            /* bump_ptr = &cells[pos] */
    add  rbump_end, rbump_ptr, x9, lsl #4     /* bump_end = bump_ptr + run */
    ret

.Lerr_alloc_node:
    EV_SAVE
    LOAD_ADDR x0, .Lstr_alloc_node
    bl   SYM(mhs_err)

.Lerr_refill_map:
    EV_SAVE
    LOAD_ADDR x0, .Lstr_refill_map
    bl   SYM(mhs_err)

/* Out-of-line slow-path call stubs for ALLOC1 / ALLOC2 / ALLOC3 */
DEF_ALLOC_STUB T_S,       L_alloc2_slow
DEF_ALLOC_STUB T_SS,      L_alloc3_slow
DEF_ALLOC_STUB T_B,       L_alloc1_slow
DEF_ALLOC_STUB T_BB,      L_alloc2_slow
DEF_ALLOC_STUB T_BB_2,    L_alloc1_slow
DEF_ALLOC_STUB T_Z_2,     L_alloc1_slow
DEF_ALLOC_STUB T_C,       L_alloc1_slow
DEF_ALLOC_STUB T_CC,      L_alloc2_slow
DEF_ALLOC_STUB T_P,       L_alloc1_slow
DEF_ALLOC_STUB T_R,       L_alloc1_slow
DEF_ALLOC_STUB T_R_2,     L_alloc1_slow
DEF_ALLOC_STUB T_O,       L_alloc1_slow
DEF_ALLOC_STUB T_CCB,     L_alloc2_slow
DEF_ALLOC_STUB T_CCB_3,   L_alloc2_slow
DEF_ALLOC_STUB T_IO_THEN, L_alloc2_slow
DEF_ALLOC_STUB CONSTR2,   L_alloc1_slow
DEF_ALLOC_STUB CASED2,    L_alloc1_slow
DEF_ALLOC_STUB COMPACT2,  L_alloc1_slow

/* L_alloc1_slow: rbump_ptr == rbump_end. Preserves x0 and x11..x13! Returns p0 in x1. */
L_alloc1_slow:
    stp  x30, x0, [sp, #-48]!
    stp  x11, x12, [sp, #16]
    stp  x13, xzr, [sp, #32]
    ldr  x8, [reng, #ASM_ENG_NUM_FREE]
    cmp  x8, #1
    b.ls 2f
    ldr  x9, [reng, #ASM_ENG_GC_FREE_FLOOR]   /* -g soft GC limit, cf. ev_alloc1 */
    cmp  x8, x9
    b.hs 1f
2:  mov  x0, #1
    bl   L_gc_for_asm
1:  bl   L_bump_refill_asm
    mov  x1, rbump_ptr
    add  rbump_ptr, rbump_ptr, #ASM_NODE_SIZE
    ldp  x13, xzr, [sp, #32]
    ldp  x11, x12, [sp, #16]
    ldp  x30, x0, [sp], #48
    ret

/* L_alloc2_slow: rbump_end - rbump_ptr < 32. Returns p0 in x1, p1 in x2. */
L_alloc2_slow:
    stp  x30, xzr, [sp, #-16]!
    ldr  x8, [reng, #ASM_ENG_NUM_FREE]
    sub  x9, rbump_end, rbump_ptr
    add  x9, x8, x9, lsr #4            /* x9 = num_free + rem */
    cmp  x9, #2
    b.ls 2f
    ldr  x10, [reng, #ASM_ENG_GC_FREE_FLOOR]  /* -g soft GC limit, cf. ev_alloc2 */
    cmp  x8, x10
    b.hs 1f
2:  mov  x0, #2
    bl   L_gc_for_asm
1:  cmp  rbump_ptr, rbump_end
    b.lo 2f
    bl   L_bump_refill_asm
2:  mov  x14, rbump_ptr
    add  rbump_ptr, rbump_ptr, #ASM_NODE_SIZE
    cmp  rbump_ptr, rbump_end
    b.lo 3f
    bl   L_bump_refill_asm
3:  mov  x1, x14
    mov  x2, rbump_ptr
    add  rbump_ptr, rbump_ptr, #ASM_NODE_SIZE
    ldp  x30, xzr, [sp], #16
    ret

/* L_alloc3_slow: rbump_end - rbump_ptr < 48. Returns p0 in x1, p1 in x2, p2 in x3. */
L_alloc3_slow:
    stp  x30, xzr, [sp, #-16]!
    ldr  x8, [reng, #ASM_ENG_NUM_FREE]
    sub  x9, rbump_end, rbump_ptr
    add  x9, x8, x9, lsr #4            /* x9 = num_free + rem */
    cmp  x9, #3
    b.ls 2f
    ldr  x10, [reng, #ASM_ENG_GC_FREE_FLOOR]  /* -g soft GC limit, cf. ev_alloc3 */
    cmp  x8, x10
    b.hs 1f
2:  mov  x0, #3
    bl   L_gc_for_asm
1:  cmp  rbump_ptr, rbump_end
    b.lo 2f
    bl   L_bump_refill_asm
2:  mov  x14, rbump_ptr
    add  rbump_ptr, rbump_ptr, #ASM_NODE_SIZE
    cmp  rbump_ptr, rbump_end
    b.lo 3f
    bl   L_bump_refill_asm
3:  mov  x15, rbump_ptr
    add  rbump_ptr, rbump_ptr, #ASM_NODE_SIZE
    cmp  rbump_ptr, rbump_end
    b.lo 4f
    bl   L_bump_refill_asm
4:  mov  x1, x14
    mov  x2, x15
    mov  x3, rbump_ptr
    add  rbump_ptr, rbump_ptr, #ASM_NODE_SIZE
    ldp  x30, xzr, [sp], #16
    ret

/* =========================================================================
 * Main dispatch jump table (indexed by tag - TAG_V_CONSTR, tags 18..150)
 * ========================================================================= */
RODATA_SECTION
    .p2align 2
L_evala_jt:
    .short L_op_V_CONSTR - L_evala       /* 18: V_CONSTR (compact C_0_2/C_1_2 or unwound return) */
    .short L_evala_primop - L_evala      /* 18: V_TAG */
    .short L_op_V_CASED - L_evala        /* 19: V_CASED */
    .short L_evala_ret - L_evala         /* 20: V_LOOKD */
    .short L_op_V_CASES - L_evala        /* 21: V_CASES */
    .short L_evala_ret - L_evala         /* 22: V_LOOKS */
    .short L_evala_primop - L_evala      /* 23: T_FIRST_REAL_TAG */
    .short L_op_T_S - L_evala            /* 24: T_S */
    .short L_op_T_K - L_evala            /* 25: T_K */
    .short L_op_T_I - L_evala            /* 26: T_I */
    .short L_op_T_B - L_evala            /* 27: T_B */
    .short L_op_T_C - L_evala            /* 28: T_C */
    .short L_op_T_A - L_evala            /* 29: T_A */
    .short L_op_T_Y - L_evala            /* 30: T_Y */
    .short L_op_T_SS - L_evala           /* 31: T_SS */
    .short L_op_T_BB - L_evala           /* 32: T_BB */
    .short L_op_T_CC - L_evala           /* 33: T_CC */
    .short L_op_T_P - L_evala            /* 34: T_P */
    .short L_op_T_R - L_evala            /* 35: T_R */
    .short L_op_T_O - L_evala            /* 36: T_O */
    .short L_op_T_U - L_evala            /* 37: T_U */
    .short L_op_T_Z - L_evala            /* 38: T_Z */
    .short L_op_T_K2 - L_evala           /* 39: T_K2 */
    .short L_op_T_K3 - L_evala           /* 40: T_K3 */
    .short L_op_T_K4 - L_evala           /* 41: T_K4 */
    .short L_op_T_CCB - L_evala          /* 42: T_CCB */
    .short L_op_T_ADD - L_evala          /* 43: T_ADD */
    .short L_op_T_SUB - L_evala          /* 44: T_SUB */
    .short L_op_T_MUL - L_evala          /* 45: T_MUL */
    .short L_op_T_QUOT - L_evala         /* 46: T_QUOT */
    .short L_op_T_REM - L_evala          /* 47: T_REM */
    .short L_op_T_SUBR - L_evala         /* 48: T_SUBR */
    .short L_op_T_ADD - L_evala          /* 49: T_UADD (same as T_ADD when WANT_OVERFLOW=0) */
    .short L_op_T_SUB - L_evala          /* 50: T_USUB */
    .short L_op_T_MUL - L_evala          /* 51: T_UMUL */
    .short L_op_T_UQUOT - L_evala        /* 52: T_UQUOT */
    .short L_op_T_UREM - L_evala         /* 53: T_UREM */
    .short L_op_T_SUBR - L_evala         /* 54: T_USUBR */
    .short L_op_T_AND - L_evala          /* 55: T_AND */
    .short L_op_T_OR - L_evala           /* 56: T_OR */
    .short L_op_T_XOR - L_evala          /* 57: T_XOR */
    .short L_op_T_SHL - L_evala          /* 58: T_SHL */
    .short L_op_T_SHR - L_evala          /* 59: T_SHR */
    .short L_op_T_ASHR - L_evala         /* 60: T_ASHR */
    .short L_op_T_EQ - L_evala           /* 61: T_EQ */
    .short L_op_T_NE - L_evala           /* 62: T_NE */
    .short L_op_T_LT - L_evala           /* 63: T_LT */
    .short L_op_T_LE - L_evala           /* 64: T_LE */
    .short L_op_T_GT - L_evala           /* 65: T_GT */
    .short L_op_T_GE - L_evala           /* 66: T_GE */
    .short L_op_T_ULT - L_evala          /* 67: T_ULT */
    .short L_op_T_ULE - L_evala          /* 68: T_ULE */
    .short L_op_T_UGT - L_evala          /* 69: T_UGT */
    .short L_op_T_UGE - L_evala          /* 70: T_UGE */
    .short L_op_T_ICMP - L_evala         /* 71: T_ICMP */
    .short L_op_T_UCMP - L_evala         /* 72: T_UCMP */
    .short L_op_T_NEG - L_evala          /* 73: T_NEG */
    .short L_op_T_NEG - L_evala          /* 74: T_UNEG (same as T_NEG when WANT_OVERFLOW=0) */
    .short L_op_T_INV - L_evala          /* 75: T_INV */
    .short L_op_T_POPCOUNT - L_evala     /* 76: T_POPCOUNT */
    .short L_op_T_CLZ - L_evala          /* 77: T_CLZ */
    .short L_op_T_CTZ - L_evala          /* 78: T_CTZ */
    .short L_op_T_SEQ - L_evala          /* 79: T_SEQ */
    .short L_op_T_C - L_evala            /* 80: T_IO_BIND */
    .short L_op_T_IO_THEN - L_evala      /* 81: T_IO_THEN */
    .short L_op_T_P - L_evala            /* 82: T_IO_RETURN */
    .short L_op_T_BSEQ - L_evala         /* 83: T_BSEQ */
    .short L_op_T_BSNE - L_evala         /* 84: T_BSNE */
    .short L_op_T_BSLT - L_evala         /* 85: T_BSLT */
    .short L_op_T_BSLE - L_evala         /* 86: T_BSLE */
    .short L_op_T_BSGT - L_evala         /* 87: T_BSGT */
    .short L_op_T_BSGE - L_evala         /* 88: T_BSGE */
    .short L_op_T_BSCMP - L_evala        /* 89: T_BSCMP */
    .short L_op_T_ADD64 - L_evala           /* 91: T_ADD64 */
    .short L_op_T_SUB64 - L_evala           /* 92: T_SUB64 */
    .short L_op_T_MUL64 - L_evala           /* 93: T_MUL64 */
    .short L_op_T_QUOT64 - L_evala          /* 94: T_QUOT64 */
    .short L_op_T_REM64 - L_evala           /* 95: T_REM64 */
    .short L_op_T_SUBR64 - L_evala          /* 96: T_SUBR64 */
    .short L_op_T_NEG64 - L_evala           /* 97: T_NEG64 */
    .short L_op_T_ADD64 - L_evala           /* 98: T_UADD64 */
    .short L_op_T_SUB64 - L_evala           /* 99: T_USUB64 */
    .short L_op_T_MUL64 - L_evala           /* 100: T_UMUL64 */
    .short L_op_T_UQUOT64 - L_evala         /* 101: T_UQUOT64 */
    .short L_op_T_UREM64 - L_evala          /* 102: T_UREM64 */
    .short L_op_T_SUBR64 - L_evala          /* 103: T_USUBR64 */
    .short L_op_T_NEG64 - L_evala           /* 104: T_UNEG64 */
    .short L_op_T_AND64 - L_evala           /* 105: T_AND64 */
    .short L_op_T_OR64 - L_evala            /* 106: T_OR64 */
    .short L_op_T_XOR64 - L_evala           /* 107: T_XOR64 */
    .short L_op_T_INV64 - L_evala           /* 108: T_INV64 */
    .short L_op_T_SHL64 - L_evala           /* 109: T_SHL64 */
    .short L_op_T_SHR64 - L_evala           /* 110: T_SHR64 */
    .short L_op_T_ASHR64 - L_evala          /* 111: T_ASHR64 */
    .short L_op_T_POPCOUNT64 - L_evala      /* 112: T_POPCOUNT64 */
    .short L_op_T_CLZ64 - L_evala           /* 113: T_CLZ64 */
    .short L_op_T_CTZ64 - L_evala           /* 114: T_CTZ64 */
    .short L_op_T_EQ64 - L_evala            /* 115: T_EQ64 */
    .short L_op_T_NE64 - L_evala            /* 116: T_NE64 */
    .short L_op_T_LT64 - L_evala            /* 117: T_LT64 */
    .short L_op_T_LE64 - L_evala            /* 118: T_LE64 */
    .short L_op_T_GT64 - L_evala            /* 119: T_GT64 */
    .short L_op_T_GE64 - L_evala            /* 120: T_GE64 */
    .short L_op_T_ULT64 - L_evala           /* 121: T_ULT64 */
    .short L_op_T_ULE64 - L_evala           /* 122: T_ULE64 */
    .short L_op_T_UGT64 - L_evala           /* 123: T_UGT64 */
    .short L_op_T_UGE64 - L_evala           /* 124: T_UGE64 */
    .short L_op_T_ICMP64 - L_evala          /* 125: T_ICMP64 */
    .short L_op_T_UCMP64 - L_evala          /* 126: T_UCMP64 */
    .short L_op_T_FADD - L_evala            /* 127: T_FADD */
    .short L_op_T_FSUB - L_evala            /* 128: T_FSUB */
    .short L_op_T_FMUL - L_evala            /* 129: T_FMUL */
    .short L_op_T_FDIV - L_evala            /* 130: T_FDIV */
    .short L_op_T_FNEG - L_evala            /* 131: T_FNEG */
    .short L_op_T_FEQ - L_evala             /* 132: T_FEQ */
    .short L_op_T_FNE - L_evala             /* 133: T_FNE */
    .short L_op_T_FLT - L_evala             /* 134: T_FLT */
    .short L_op_T_FLE - L_evala             /* 135: T_FLE */
    .short L_op_T_FGT - L_evala             /* 136: T_FGT */
    .short L_op_T_FGE - L_evala             /* 137: T_FGE */
    .short L_op_T_DADD - L_evala            /* 138: T_DADD */
    .short L_op_T_DSUB - L_evala            /* 139: T_DSUB */
    .short L_op_T_DMUL - L_evala            /* 140: T_DMUL */
    .short L_op_T_DDIV - L_evala            /* 141: T_DDIV */
    .short L_op_T_DNEG - L_evala            /* 142: T_DNEG */
    .short L_op_T_DEQ - L_evala             /* 143: T_DEQ */
    .short L_op_T_DNE - L_evala             /* 144: T_DNE */
    .short L_op_T_DLT - L_evala             /* 145: T_DLT */
    .short L_op_T_DLE - L_evala             /* 146: T_DLE */
    .short L_op_T_DGT - L_evala             /* 147: T_DGT */
    .short L_op_T_DGE - L_evala             /* 148: T_DGE */
    .short L_op_T_BSAPPEND - L_evala        /* 149: T_BSAPPEND */
    .short L_op_T_BSAPPENDDOT - L_evala     /* 150: T_BSAPPENDDOT */

/* =========================================================================
 * Error message strings
 * ========================================================================= */
RODATA_SECTION
.Lstr_case_constr: .asciz "CASE: no CONSTR"
.Lstr_binint0:     .asciz "BININT 0"
.Lstr_binint1:     .asciz "BININT 1"
.Lstr_unint0:      .asciz "UNINT 0"
.Lstr_binint640:   .asciz "BININT64 0"
.Lstr_binint641:   .asciz "BININT64 1"
.Lstr_shint640:    .asciz "SHINT64 0"
.Lstr_shint641:    .asciz "SHINT64 1"
.Lstr_unint640:    .asciz "UNINT64 0"
.Lstr_binflt0:     .asciz "BINFLT 0"
.Lstr_binflt1:     .asciz "BINFLT 1"
.Lstr_unflt0:      .asciz "UNFLT 0"
.Lstr_bindbl0:     .asciz "BINDBL 0"
.Lstr_bindbl1:     .asciz "BINDBL 1"
.Lstr_undbl0:      .asciz "UNDBL 0"
.Lstr_binbs0:      .asciz "BINBS 0"
.Lstr_binbs1:      .asciz "BINBS 1"
.Lstr_alloc_node:  .asciz "alloc_node"
.Lstr_refill_map:  .asciz "bump_refill: free_map"

    .data
    .p2align 3
    .globl SYM(evala_jit_helpers)
SYM(evala_jit_helpers):
    .quad L_evala
    .quad L_evala_top
    .quad L_evala_ret
    .quad L_evala_gobool
    .quad L_evala_yield
    .quad L_bump_refill_asm
    .quad L_alloc1_slow
    .quad L_jit_yield
    .quad L_evala_stackerr
    .quad L_evala_raise_div0
    .quad L_evala_raise_ovf
    .quad L_jit_evala
    .quad L_jit_yield_loop

#endif /* HAS_ASM && __aarch64__ */
