/* Copyright 2023,2024,2025,2026 Lennart Augustsson
 * See LICENSE file for full license.
 *
 * x86-64 (System V ABI) assembly evaluator (L_evala) and C-ABI wrapper (evali).
 * Enabled only for the standard build configuration:
 *   BUMP_ALLOC=1, STACKOVL=1, WANT_OVERFLOW=0, EXTRASANITY=0.
 * See doc/JIT.md for the calling convention and design.
 */
#ifndef EVAL_ASM_DEFS_H
#include "config.h"
#include "eval_asm_defs.h"
#endif

#if HAS_ASM && defined(__x86_64__) && !defined(_WIN32)

.intel_syntax noprefix

/* Platform-specific symbol & section macros (Mach-O vs ELF) */
#if defined(__APPLE__)
#define SYM(name)           _##name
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
#define RODATA_SECTION      .section .rodata
.macro FUNC_START name
    .text
    .p2align 4
    .globl SYM(\name)
    .type SYM(\name), @function
SYM(\name):
.endm
.macro FUNC_END name
    .size SYM(\name), .-SYM(\name)
.endm
#endif

/* =========================================================================
 * Pinned "global" registers (all 6 System V callee-saved GPRs)
 *   rax = rn (current NODEPTR, entry arg & return value)
 *   rbx = rstack_ptr (pointer stack top, grows downward)
 *   rbp = reng (struct engine *eng)
 *   r12 = rstk (entry rstack_ptr for current L_evala call)
 *   r13 = rstack_limit (pointer stack overflow limit, read-only)
 *   r14 = rbump_ptr (bump allocator cursor)
 *   r15 = rbump_end (bump allocator end)
 *
 * Unpinned caller-saved temporaries:
 *   rdi (JR_R1), rsi (JR_R2), r8..r11 (JR_T0..JR_T3), rcx, rdx (scratch)
 *
 * C-stack invariant:
 *   rsp % 16 == 0 everywhere inside L_evala_top / handlers / JIT code.
 *   `call L_evala` pushes 8B ret_pc (rsp % 16 == 8); L_evala pushes rstk (r12),
 *   restoring rsp % 16 == 0.  EVALA_RET does `pop r12; ret`.
 * ========================================================================= */
#define rn            rax
#define rn_d          eax
#define rn_b          al
#define rstack_ptr    rbx
#define reng          rbp
#define rstk          r12
#define rstack_limit  r13
#define rbump_ptr     r14
#define rbump_end     r15

/* =========================================================================
 * Reusable zero-cost macros
 * ========================================================================= */

/* Flush / reload mutable hot engine fields around C calls (longjmp-safe).
 * glob_slice lives directly in [reng + ASM_ENG_GLOB_SLICE]. */
.macro EV_SAVE
    mov  [reng + ASM_ENG_STACK_PTR], rstack_ptr
    mov  [reng + ASM_ENG_BUMP_PTR], rbump_ptr
    mov  [reng + ASM_ENG_BUMP_END], rbump_end
.endm

.macro EV_LOAD
    mov  rstack_ptr, [reng + ASM_ENG_STACK_PTR]
    mov  rbump_ptr, [reng + ASM_ENG_BUMP_PTR]
    mov  rbump_end, [reng + ASM_ENG_BUMP_END]
.endm

/* Require at least k arguments on the stack above rstk, else return WHNF/PAP. */
.macro CHECK k
    lea  rcx, [rstack_ptr + \k * 8]
    cmp  rstk, rcx
    jb   L_evala_ret
.endm

/* Fast-path bump allocation of 1, 2, or 3 cells into rdi / rdi,rsi / rdi,rsi,rdx.
 * Slow-path call stubs live out-of-line at the bottom of .text so the fast
 * path has zero taken branches and zero inline cold code. */
.macro ALLOC1 tag
    cmp  rbump_ptr, rbump_end
    je   .Lcold_alloc_\tag
    mov  rdi, rbump_ptr
    add  rbump_ptr, ASM_NODE_SIZE
.Lret_alloc_\tag:
.endm

.macro ALLOC2 tag
    lea  rcx, [rbump_ptr + 2 * ASM_NODE_SIZE]
    cmp  rcx, rbump_end
    ja   .Lcold_alloc_\tag
    mov  rdi, rbump_ptr
    lea  rsi, [rbump_ptr + ASM_NODE_SIZE]
    mov  rbump_ptr, rcx
.Lret_alloc_\tag:
.endm

.macro ALLOC3 tag
    lea  rcx, [rbump_ptr + 3 * ASM_NODE_SIZE]
    cmp  rcx, rbump_end
    ja   .Lcold_alloc_\tag
    mov  rdi, rbump_ptr
    lea  rsi, [rbump_ptr + ASM_NODE_SIZE]
    lea  rdx, [rbump_ptr + 2 * ASM_NODE_SIZE]
    mov  rbump_ptr, rcx
.Lret_alloc_\tag:
.endm

.macro DEF_ALLOC_STUB tag, slowfn
.Lcold_alloc_\tag:
    call \slowfn
    jmp  .Lret_alloc_\tag
.endm

/* Write a 2-word heap cell [dst+0] = f, [dst+8] = a. */
.macro SETCELL f, a, dst
    mov  [\dst], \f
    mov  [\dst + 8], \a
.endm

.macro SETCELL_IMM tagimm, a, dst
    mov  qword ptr [\dst], \tagimm
    mov  [\dst + 8], \a
.endm

.macro EVALA_RET
    pop  rstk
    ret
.endm

/* Branch to \fail if 32-bit \reg is not a virtual V_CONSTR with exactly \nn fields
 * (for \nn = 0, 1, or 2; clobbers ecx). */
.macro BRANCH_IF_NOT_CONSTR reg, nn, fail
    mov  ecx, \reg
    and  ecx, ASM_CONSTR_MASK
    cmp  ecx, (COMB_CONSTR0 | (\nn << ASM_CONSTR_NARG_SHIFT))
    jne  \fail
.endm

/* Increment a per-engine 64-bit GCRED counter. */
.macro INC_COUNTER off
#if GCRED
    inc  qword ptr [reng + \off]
#endif
.endm

/* =========================================================================
 * C-ABI entry point: NODEPTR evali(struct engine *eng, NODEPTR an)
 *   System V: rdi = eng, rsi = an; returns NODEPTR in rax.
 * ========================================================================= */
FUNC_START evali
    /* Entry rsp % 16 == 8. Push 6 callee-saved regs (48B) + 8B pad -> rsp % 16 == 0. */
    push rbp
    push rbx
    push r12
    push r13
    push r14
    push r15
    sub  rsp, 8

    mov  reng, rdi
    mov  rn, rsi
    EV_LOAD
    mov  rstack_limit, [reng + ASM_ENG_STACK_LIMIT]

    mov  rstk, rstack_ptr
    call L_evala

    /* Normalize unwound spine back to a single WHNF NODEPTR for C callers. */
    cmp  rstack_ptr, rstk
    je   1f
    mov  rn, [rstk - 8]
    mov  rstack_ptr, rstk
1:
    EV_SAVE

    add  rsp, 8
    pop  r15
    pop  r14
    pop  r13
    pop  r12
    pop  rbx
    pop  rbp
    ret
FUNC_END evali

/* =========================================================================
 * Assembly-ABI evaluator: L_evala
 *   Entry: rn (rax) = node to evaluate; global registers live; rsp % 16 == 8.
 *   Exit:  rn (rax) = leftmost fun (basic value cell, V_CONSTR, or PAP head);
 *          rstack_ptr holds any unwound AP spine above caller's rstack_ptr;
 *          rstk preserved; rsp % 16 == 0 in caller.
 * ========================================================================= */
    .p2align 5
L_evala:
    push rstk
    mov  rstk, rstack_ptr

L_evala_top:
    dec  dword ptr [reng + ASM_ENG_GLOB_SLICE]
    jle  L_evala_yield

L_evala_unwind:
    test rn_b, 2                       /* bit 1 clear -> real pointer (AP / data) */
    jz   1f

L_evala_virt:
    mov  edi, rn_d
    shr  edi, 2
    and  edi, 0x7ff                    /* virtual tag (>= TAG_V_CONSTR) */
L_evala_dispatch:
    lea  ecx, [rdi - TAG_V_CONSTR]
    cmp  ecx, (TAG_EVALA_LAST - TAG_V_CONSTR)
    ja   L_evala_primop
    lea  r10, [rip + L_evala_jt]
    movsxd r11, dword ptr [r10 + rcx * 4]
    add  r10, r11
    jmp  r10

L_evala_ret_from_helper:
    add  rsp, 8                        /* discard L_eval_binint / unint / binbs ret_pc */
L_evala_ret:
    EVALA_RET

/* Pre-unwound evala entries for V_CASED (avoids re-loading peeked APs):
 *   L_evala_pre2: rax = f2, rdi = AP1, rsi = AP2 -> PUSH(AP1), PUSH(AP2), eval(f2).
 *   L_evala_pre1: rax = f1 (virtual), rdi = AP1 -> PUSH(AP1), dispatch(f1). */
L_evala_pre2:
    push rstk
    mov  rstk, rstack_ptr
    lea  rcx, [rstack_ptr - 8]
    cmp  rcx, rstack_limit
    jbe  L_evala_stackerr
    sub  rstack_ptr, 16
    mov  [rstack_ptr + 8], rdi
    mov  [rstack_ptr], rsi
    jmp  L_evala_top

L_evala_pre1:
    push rstk
    mov  rstk, rstack_ptr
    cmp  rstack_ptr, rstack_limit
    jbe  L_evala_stackerr
    sub  rstack_ptr, 8
    mov  [rstack_ptr], rdi
    dec  dword ptr [reng + ASM_ENG_GLOB_SLICE]
    jle  L_evala_yield
    jmp  L_evala_virt

1:  mov  rcx, [rn]                     /* f = FUN(n) */
    test cl, 1                         /* !is_AP(f) -> data node (bit 0 BEFORE bit 1!) */
    jnz  L_evala_data
    cmp  rstack_ptr, rstack_limit      /* STACKOVL */
    jbe  L_evala_stackerr
    sub  rstack_ptr, 8
    mov  [rstack_ptr], rn              /* PUSH(n) */
    mov  rn, rcx                       /* n = f */
    test cl, 2                         /* still real pointer -> continue */
    jz   1b
    jmp  L_evala_virt

L_evala_data:
    cmp  rcx, DATA_TAG_IND             /* D_IND (2)? */
    je   2f
    cmp  rcx, ASM_MK_DATA_TAG(TAG_D_IO_CCALL) /* < 14 -> D_INT..D_WEAK = WHNF! */
    jae  5f
    EVALA_RET
2:  /* Chase and short-circuit D_IND chain */
    mov  rcx, rn
3:  mov  rcx, [rcx + 8]                /* rcx = ARG(rcx) */
    test cl, 2                         /* virtual -> stop */
    jnz  4f
    mov  rdx, [rcx]
    cmp  rdx, DATA_TAG_IND
    je   3b
4:  mov  [rn + 8], rcx                 /* short-circuit original IND */
    mov  rn, rcx
    test cl, 2                         /* real pointer -> continue unwind */
    jz   1b
    jmp  L_evala_virt
5:  /* Data node tag >= D_IO_CCALL (14): D_JIT is hottest, followed by compact C_0_2/C_1_2. */
    cmp  rcx, DATA_TAG_JIT
    ja   L_evala_ret                   /* > DATA_TAG_JIT -> compact C_0_2 / C_1_2 WHNF! */
    jne  6f
    mov  rdi, [rn + 8]                 /* JR_R1 = struct jit_desc * */
    jmp  qword ptr [rdi + ASM_JIT_DESC_CODE]
6:  mov  rdi, rcx
    shr  rdi, 2
    cmp  edi, TAG_D_BADDYN
    je   L_op_D_BADDYN
    jmp  L_evala_primop

/* =========================================================================
 * Special data handlers (D_BADDYN)
 * ========================================================================= */
L_op_D_BADDYN:
    EV_SAVE
    mov  rdi, [rn + 8]                 /* CSTR(n) */
    and  rsp, -16
    call SYM(mhs_err_baddyn)

/* =========================================================================
 * Combinators
 * ========================================================================= */

/* S x y z = x z (y z) */
L_op_T_S:
    CHECK 3
    ALLOC2 T_S                         /* rdi = p0, rsi = p1 */
    mov  r8,  [rstack_ptr]
    mov  r9,  [rstack_ptr + 8]         /* TOP(0), TOP(1) */
    mov  r10, [rstack_ptr + 16]        /* n = TOP(2) */
    add  rstack_ptr, 8                 /* POP(3 - 2) */
    mov  rn,  [r8 + 8]                 /* x */
    mov  r11, [r9 + 8]                 /* y */
    mov  rcx, [r10 + 8]                /* z */
    SETCELL r11, rcx, rsi              /* p1 = (y z) */
    SETCELL rn,  rcx, rdi              /* p0 = (x z) */
    SETCELL rdi, rsi, r10              /* n  = (p0 p1) */
    mov  [rstack_ptr], rdi             /* TOP(0) = p0 */
    jmp  L_evala_top

/* S' x y z w = x (y w) (z w) */
L_op_T_SS:
    CHECK 4
    ALLOC3 T_SS                        /* rdi = p0, rsi = p1, rdx = p2 */
    mov  r8,  [rstack_ptr]
    mov  r9,  [rstack_ptr + 8]         /* TOP(0), TOP(1) */
    mov  r10, [rstack_ptr + 16]
    mov  r11, [rstack_ptr + 24]        /* TOP(2), n = TOP(3) */
    add  rstack_ptr, 16                /* POP(4 - 2) */
    mov  rn,  [r8 + 8]                 /* x */
    mov  r8,  [r9 + 8]                 /* y */
    mov  r9,  [r10 + 8]                /* z */
    mov  rcx, [r11 + 8]                /* w */
    SETCELL r8,  rcx, rsi              /* p1 = (y w) */
    SETCELL r9,  rcx, rdx              /* p2 = (z w) */
    SETCELL rn,  rsi, rdi              /* p0 = (x p1) */
    SETCELL rdi, rdx, r11              /* n  = (p0 p2) */
    mov  [rstack_ptr], rdi             /* TOP(0) = p0 */
    jmp  L_evala_top

/* K x y = *x */
L_op_T_K:
    CHECK 2
    mov  r8, [rstack_ptr]
    mov  r9, [rstack_ptr + 8]          /* TOP(0), n = TOP(1) */
    add  rstack_ptr, 16                /* POP(2) */
    mov  rn, [r8 + 8]                  /* x */
    SETCELL_IMM DATA_TAG_IND, rn, r9   /* SETIND(n, x) */
    jmp  L_evala_top

/* A x y = *y */
L_op_T_A:
    CHECK 2
    mov  r9, [rstack_ptr + 8]          /* n = TOP(1) */
    add  rstack_ptr, 16                /* POP(2) */
    mov  rn, [r9 + 8]                  /* y */
    SETCELL_IMM DATA_TAG_IND, rn, r9   /* SETIND(n, y) */
    jmp  L_evala_top

/* U x y = y x */
L_op_T_U:
    CHECK 2
    mov  r8, [rstack_ptr]
    mov  r9, [rstack_ptr + 8]          /* TOP(0), n = TOP(1) */
    add  rstack_ptr, 8                 /* POP(2 - 1) */
    mov  r10, [r8 + 8]                 /* x */
    mov  rn,  [r9 + 8]                 /* y */
    SETCELL rn, r10, r9                /* n = (y x) */
    jmp  L_evala_top

/* I x = *x */
L_op_T_I:
    CHECK 1
    mov  r8, [rstack_ptr]              /* n = TOP(0) */
    add  rstack_ptr, 8                 /* POP(1) */
    mov  rn, [r8 + 8]                  /* x */
    SETCELL_IMM DATA_TAG_IND, rn, r8   /* SETIND(n, x) */
    jmp  L_evala_top

/* n@(Y x) = x n */
L_op_T_Y:
    CHECK 1
    mov  r8, [rstack_ptr]              /* n = TOP(0); POP(1 - 1) */
    mov  rn, [r8 + 8]                  /* x */
    SETCELL rn, r8, r8                 /* n = (x n) */
    jmp  L_evala_top

/* B x y z = x (y z) */
L_op_T_B:
    CHECK 3
    ALLOC1 T_B                         /* rdi = p0 */
    mov  r8,  [rstack_ptr]
    mov  r9,  [rstack_ptr + 8]         /* TOP(0), TOP(1) */
    mov  r10, [rstack_ptr + 16]        /* n = TOP(2) */
    add  rstack_ptr, 16                /* POP(3 - 1) */
    mov  rn,  [r8 + 8]                 /* x */
    mov  r11, [r9 + 8]                 /* y */
    mov  rcx, [r10 + 8]                /* z */
    SETCELL r11, rcx, rdi              /* p0 = (y z) */
    SETCELL rn,  rdi, r10              /* n  = (x p0) */
    jmp  L_evala_top

/* B' x y z w = x y (z w)  |  B' x y = B (x y) */
L_op_T_BB:
    mov  rcx, rstk
    sub  rcx, rstack_ptr
    cmp  rcx, (4 * 8)
    jl   L_op_T_BB_2
    ALLOC2 T_BB                        /* rdi = p0, rsi = p1 */
    mov  r8,  [rstack_ptr]
    mov  r9,  [rstack_ptr + 8]         /* TOP(0), TOP(1) */
    mov  r10, [rstack_ptr + 16]
    mov  r11, [rstack_ptr + 24]        /* TOP(2), n = TOP(3) */
    add  rstack_ptr, 16                /* POP(4 - 2) */
    mov  rn,  [r8 + 8]                 /* x */
    mov  r8,  [r9 + 8]                 /* y */
    mov  rdx, [r10 + 8]                /* z */
    mov  rcx, [r11 + 8]                /* w */
    SETCELL rdx, rcx, rsi              /* p1 = (z w) */
    SETCELL rn,  r8,  rdi              /* p0 = (x y) */
    SETCELL_IMM COMB_B, rdi, r9        /* TOP(1) = (B p0), share (x y) */
    SETCELL rdi, rsi, r11              /* n  = (p0 p1) */
    mov  [rstack_ptr], rdi             /* TOP(0) = p0 */
    jmp  L_evala_top
L_op_T_BB_2:
    cmp  rcx, (2 * 8)
    jl   L_evala_ret
    ALLOC1 T_BB_2
    INC_COUNTER ASM_ENG_RED_BB
    mov  r8, [rstack_ptr]
    mov  r9, [rstack_ptr + 8]          /* TOP(0), n = TOP(1) */
    add  rstack_ptr, 8                 /* POP(2 - 1) */
    mov  r10, [r8 + 8]                 /* x */
    mov  r11, [r9 + 8]                 /* y */
    SETCELL r10, r11, rdi              /* p0 = (x y) */
    mov  rn_d, COMB_B
    SETCELL rn, rdi, r9                /* n = (B p0) */
    jmp  L_evala_top

/* Z x y z = x y  |  Z x y = K (x y) */
L_op_T_Z:
    mov  rcx, rstk
    sub  rcx, rstack_ptr
    cmp  rcx, (3 * 8)
    jl   L_op_T_Z_2
    mov  r8,  [rstack_ptr]
    mov  r9,  [rstack_ptr + 8]         /* TOP(0), TOP(1) */
    mov  r10, [rstack_ptr + 16]        /* n = TOP(2) */
    add  rstack_ptr, 16                /* POP(3 - 1) */
    mov  rn,  [r8 + 8]                 /* x */
    mov  r11, [r9 + 8]                 /* y */
    SETCELL_IMM COMB_K, r10, r9        /* TOP(1) = (K n), share (x y) */
    SETCELL rn, r11, r10               /* n = (x y) */
    jmp  L_evala_top
L_op_T_Z_2:
    cmp  rcx, (2 * 8)
    jl   L_evala_ret
    ALLOC1 T_Z_2
    INC_COUNTER ASM_ENG_RED_Z
    mov  r8, [rstack_ptr]
    mov  r9, [rstack_ptr + 8]          /* TOP(0), n = TOP(1) */
    add  rstack_ptr, 8                 /* POP(2 - 1) */
    mov  r10, [r8 + 8]                 /* x */
    mov  r11, [r9 + 8]                 /* y */
    SETCELL r10, r11, rdi              /* p0 = (x y) */
    mov  rn_d, COMB_K
    SETCELL rn, rdi, r9                /* n = (K p0) */
    jmp  L_evala_top

/* C x y z = x z y  (also IO.>>=) */
L_op_T_C:
    CHECK 3
    ALLOC1 T_C                         /* rdi = p0 */
    mov  r8,  [rstack_ptr]
    mov  r9,  [rstack_ptr + 8]         /* TOP(0), TOP(1) */
    mov  r10, [rstack_ptr + 16]        /* n = TOP(2) */
    add  rstack_ptr, 8                 /* POP(3 - 2) */
    mov  rn,  [r8 + 8]                 /* x */
    mov  r11, [r9 + 8]                 /* y */
    mov  rcx, [r10 + 8]                /* z */
    SETCELL rn,  rcx, rdi              /* p0 = (x z) */
    SETCELL rdi, r11, r10              /* n  = (p0 y) */
    mov  [rstack_ptr], rdi             /* TOP(0) = p0 */
    jmp  L_evala_top

/* C' x y z w = x (y w) z */
L_op_T_CC:
    CHECK 4
    ALLOC2 T_CC                        /* rdi = p0, rsi = p1 */
    mov  r8,  [rstack_ptr]
    mov  r9,  [rstack_ptr + 8]         /* TOP(0), TOP(1) */
    mov  r10, [rstack_ptr + 16]
    mov  r11, [rstack_ptr + 24]        /* TOP(2), n = TOP(3) */
    add  rstack_ptr, 16                /* POP(4 - 2) */
    mov  rn,  [r8 + 8]                 /* x */
    mov  r8,  [r9 + 8]                 /* y */
    mov  r9,  [r10 + 8]                /* z */
    mov  rcx, [r11 + 8]                /* w */
    SETCELL r8,  rcx, rsi              /* p1 = (y w) */
    SETCELL rn,  rsi, rdi              /* p0 = (x p1) */
    SETCELL rdi, r9,  r11              /* n  = (p0 z) */
    mov  [rstack_ptr], rdi             /* TOP(0) = p0 */
    jmp  L_evala_top

/* P x y z = z x y  (also IO.return) */
L_op_T_P:
    CHECK 3
    ALLOC1 T_P                         /* rdi = p0 */
    mov  r8,  [rstack_ptr]
    mov  r9,  [rstack_ptr + 8]         /* TOP(0), TOP(1) */
    mov  r10, [rstack_ptr + 16]        /* n = TOP(2) */
    add  rstack_ptr, 8                 /* POP(3 - 2) */
    mov  r11, [r8 + 8]                 /* x */
    mov  rcx, [r9 + 8]                 /* y */
    mov  rn,  [r10 + 8]                /* z */
    SETCELL rn,  r11, rdi              /* p0 = (z x) */
    SETCELL rdi, rcx, r10              /* n  = (p0 y) */
    mov  [rstack_ptr], rdi             /* TOP(0) = p0 */
    jmp  L_evala_top

/* R x y z = y z x  |  R x y = C y x */
L_op_T_R:
    mov  rcx, rstk
    sub  rcx, rstack_ptr
    cmp  rcx, (3 * 8)
    jl   L_op_T_R_2
    ALLOC1 T_R                         /* rdi = p0 */
    mov  r8,  [rstack_ptr]
    mov  r9,  [rstack_ptr + 8]         /* TOP(0), TOP(1) */
    mov  r10, [rstack_ptr + 16]        /* n = TOP(2) */
    add  rstack_ptr, 8                 /* POP(3 - 2) */
    mov  r11, [r8 + 8]                 /* x */
    mov  rn,  [r9 + 8]                 /* y */
    mov  rcx, [r10 + 8]                /* z */
    SETCELL rn,  rcx, rdi              /* p0 = (y z) */
    SETCELL rdi, r11, r10              /* n  = (p0 x) */
    mov  [rstack_ptr], rdi             /* TOP(0) = p0 */
    jmp  L_evala_top
L_op_T_R_2:
    cmp  rcx, (2 * 8)
    jl   L_evala_ret
    ALLOC1 T_R_2
    INC_COUNTER ASM_ENG_RED_R
    mov  r8, [rstack_ptr]
    mov  r9, [rstack_ptr + 8]          /* TOP(0), n = TOP(1); POP(2 - 2) */
    mov  r10, [r8 + 8]                 /* x */
    mov  r11, [r9 + 8]                 /* y */
    mov  rn_d, COMB_C
    SETCELL rn,  r11, rdi              /* p0 = (C y) */
    SETCELL rdi, r10, r9               /* n  = (p0 x) */
    mov  [rstack_ptr], rdi             /* TOP(0) = p0 */
    jmp  L_evala_top

/* O x y z w = w x y */
L_op_T_O:
    CHECK 4
    ALLOC1 T_O                         /* rdi = p0 */
    mov  r8,  [rstack_ptr]
    mov  r9,  [rstack_ptr + 8]         /* TOP(0), TOP(1) */
    mov  r10, [rstack_ptr + 24]        /* n = TOP(3) */
    add  rstack_ptr, 16                /* POP(4 - 2) */
    mov  r11, [r8 + 8]                 /* x */
    mov  rcx, [r9 + 8]                 /* y */
    mov  rn,  [r10 + 8]                /* w */
    SETCELL rn,  r11, rdi              /* p0 = (w x) */
    SETCELL rdi, rcx, r10              /* n  = (p0 y) */
    mov  [rstack_ptr], rdi             /* TOP(0) = p0 */
    jmp  L_evala_top

/* K2 x y z = *x  |  K2 x y = K x */
L_op_T_K2:
    mov  rcx, rstk
    sub  rcx, rstack_ptr
    cmp  rcx, (3 * 8)
    jl   L_op_T_K2_2
    mov  r8, [rstack_ptr]              /* TOP(0) */
    mov  r9, [rstack_ptr + 16]         /* n = TOP(2) */
    add  rstack_ptr, 24                /* POP(3) */
    mov  rn, [r8 + 8]                  /* x */
    SETCELL_IMM DATA_TAG_IND, rn, r9   /* SETIND(n, x) */
    jmp  L_evala_top
L_op_T_K2_2:
    cmp  rcx, (2 * 8)
    jl   L_evala_ret
    INC_COUNTER ASM_ENG_RED_K2
    mov  r8, [rstack_ptr]
    mov  r9, [rstack_ptr + 8]          /* TOP(0), n = TOP(1) */
    add  rstack_ptr, 8                 /* POP(2 - 1) */
    mov  r10, [r8 + 8]                 /* x */
    mov  rn_d, COMB_K
    SETCELL rn, r10, r9                /* n = (K x) */
    jmp  L_evala_top

/* K3 x y z w = *x  |  K3 x y = K2 x */
L_op_T_K3:
    mov  rcx, rstk
    sub  rcx, rstack_ptr
    cmp  rcx, (4 * 8)
    jl   L_op_T_K3_2
    mov  r8, [rstack_ptr]              /* TOP(0) */
    mov  r9, [rstack_ptr + 24]         /* n = TOP(3) */
    add  rstack_ptr, 32                /* POP(4) */
    mov  rn, [r8 + 8]                  /* x */
    SETCELL_IMM DATA_TAG_IND, rn, r9
    jmp  L_evala_top
L_op_T_K3_2:
    cmp  rcx, (2 * 8)
    jl   L_evala_ret
    INC_COUNTER ASM_ENG_RED_K3
    mov  r8, [rstack_ptr]
    mov  r9, [rstack_ptr + 8]
    add  rstack_ptr, 8
    mov  r10, [r8 + 8]
    mov  rn_d, COMB_K2
    SETCELL rn, r10, r9
    jmp  L_evala_top

/* K4 x y z w v = *x  |  K4 x y = K3 x */
L_op_T_K4:
    mov  rcx, rstk
    sub  rcx, rstack_ptr
    cmp  rcx, (5 * 8)
    jl   L_op_T_K4_2
    mov  r8, [rstack_ptr]              /* TOP(0) */
    mov  r9, [rstack_ptr + 32]         /* n = TOP(4) */
    add  rstack_ptr, 40                /* POP(5) */
    mov  rn, [r8 + 8]                  /* x */
    SETCELL_IMM DATA_TAG_IND, rn, r9
    jmp  L_evala_top
L_op_T_K4_2:
    cmp  rcx, (2 * 8)
    jl   L_evala_ret
    INC_COUNTER ASM_ENG_RED_K4
    mov  r8, [rstack_ptr]
    mov  r9, [rstack_ptr + 8]
    add  rstack_ptr, 8
    mov  r10, [r8 + 8]
    mov  rn_d, COMB_K3
    SETCELL rn, r10, r9
    jmp  L_evala_top

/* C'B x y z w = x z (y w)  |  C'B x y z = B (x z) y */
L_op_T_CCB:
    mov  rcx, rstk
    sub  rcx, rstack_ptr
    cmp  rcx, (4 * 8)
    jl   L_op_T_CCB_3
    ALLOC2 T_CCB                       /* rdi = p0, rsi = p1 */
    mov  r8,  [rstack_ptr]
    mov  r9,  [rstack_ptr + 8]         /* TOP(0), TOP(1) */
    mov  r10, [rstack_ptr + 16]
    mov  r11, [rstack_ptr + 24]        /* TOP(2), n = TOP(3) */
    add  rstack_ptr, 16                /* POP(4 - 2) */
    mov  rn,  [r8 + 8]                 /* x */
    mov  r8,  [r9 + 8]                 /* y */
    mov  r9,  [r10 + 8]                /* z */
    mov  rcx, [r11 + 8]                /* w */
    SETCELL r8,  rcx, rsi              /* p1 = (y w) */
    SETCELL rn,  r9,  rdi              /* p0 = (x z) */
    SETCELL rdi, rsi, r11              /* n  = (p0 p1) */
    mov  [rstack_ptr], rdi             /* TOP(0) = p0 */
    jmp  L_evala_top
L_op_T_CCB_3:
    cmp  rcx, (3 * 8)
    jl   L_evala_ret
    ALLOC2 T_CCB_3                     /* rdi = p0, rsi = p1 */
    INC_COUNTER ASM_ENG_RED_CCB
    mov  r8,  [rstack_ptr]
    mov  r9,  [rstack_ptr + 8]         /* TOP(0), TOP(1) */
    mov  r10, [rstack_ptr + 16]        /* n = TOP(2) */
    add  rstack_ptr, 8                 /* POP(3 - 2) */
    mov  r11, [r8 + 8]                 /* x */
    mov  rcx, [r9 + 8]                 /* y */
    mov  rdx, [r10 + 8]                /* z */
    SETCELL r11, rdx, rsi              /* p1 = (x z) */
    mov  rn_d, COMB_B
    SETCELL rn,  rsi, rdi              /* p0 = (B p1) */
    SETCELL rdi, rcx, r10              /* n  = (p0 y) */
    mov  [rstack_ptr], rdi             /* TOP(0) = p0 */
    jmp  L_evala_top

/* IO.>> x y z = x z (K y) */
L_op_T_IO_THEN:
    CHECK 3
    ALLOC2 T_IO_THEN                   /* rdi = p0, rsi = p1 */
    mov  r8,  [rstack_ptr]
    mov  r9,  [rstack_ptr + 8]         /* TOP(0), TOP(1) */
    mov  r10, [rstack_ptr + 16]        /* n = TOP(2) */
    add  rstack_ptr, 8                 /* POP(3 - 2) */
    mov  rn,  [r8 + 8]                 /* x */
    mov  r11, [r9 + 8]                 /* y */
    mov  rcx, [r10 + 8]                /* z */
    SETCELL_IMM COMB_K, r11, rsi       /* p1 = (K y) */
    SETCELL rn,  rcx, rdi              /* p0 = (x z) */
    SETCELL rdi, rsi, r10              /* n  = (p0 p1) */
    mov  [rstack_ptr], rdi             /* TOP(0) = p0 */
    jmp  L_evala_top

/* seq x y = eval(x); *y */
L_op_T_SEQ:
    CHECK 2
    mov  r8, [rstack_ptr]
    mov  r9, [rstack_ptr + 8]          /* TOP(0), n = TOP(1) */
    mov  rn, [r8 + 8]                  /* x */
    test rn_b, 2                       /* virtual -> evaluate */
    jnz  .Lseq_eval
    mov  r10, [rn]
    test r10b, 1                       /* data node -> check if WHNF */
    jnz  .Lseq_data
.Lseq_eval:
    sub  rsp, 16
    mov  [rsp], rstack_ptr             /* save pre-call rstack_ptr (rsp % 16 == 0) */
    call L_evala
    mov  rstack_ptr, [rsp]             /* discard any unwound spine from x */
    add  rsp, 16
    mov  r9, [rstack_ptr + 8]          /* reload n = TOP(1) after GC */
.Lseq_done:
    add  rstack_ptr, 16                /* POP(2) */
    mov  rn, [r9 + 8]                  /* y */
    SETCELL_IMM DATA_TAG_IND, rn, r9   /* SETIND(n, y) */
    jmp  L_evala_top
.Lseq_data:
    cmp  r10, DATA_TAG_IND             /* D_IND? must evaluate */
    je   .Lseq_eval
    cmp  r10, ASM_MK_DATA_TAG(TAG_D_IO_CCALL) /* D_INT..D_WEAK = WHNF */
    jb   .Lseq_done
    jmp  .Lseq_eval

/* =========================================================================
 * Constructor compaction (V_CONSTR): compact saturated C_0_2 / C_1_2 in place
 * ========================================================================= */
L_op_V_CONSTR:
    mov  ecx, rn_d
    shr  ecx, 14                       /* k>>1 in bits 0..9, nn in bits 10..17 */
    cmp  ecx, 0x800                    /* nn == 2 && k <= 1 ? */
    jne  L_evala_ret
    mov  r8, rstk
    sub  r8, rstack_ptr
    cmp  r8, 16                        /* saturated (2 args on stack)? */
    jl   L_evala_ret                   /* PAP (:) or ((:) x) -> return unwound */
    mov  r8,  [rstack_ptr]             /* TOP(0) = AP(C_k_2, e0) */
    mov  r9,  [rstack_ptr + 8]         /* TOP(1) = outer redex AP(..., e1) */
    mov  r10, [r8 + 8]                 /* e0 */
    mov  r11, [r9 + 8]                 /* e1 */
    mov  ecx, rn_d
    shr  ecx, 13
    and  ecx, 1                        /* rcx = k (0 or 1), upper 32 bits zeroed */
    or   r10, 1                        /* e0 | 1 */
    or   r11, rcx                      /* e1 | k */
    SETCELL r10, r11, r9               /* overwrite outer redex with compact C_k_2 */
    add  rstack_ptr, 16
    mov  rn, r9                        /* return compact cell ptr */
    EVALA_RET

/* =========================================================================
 * Case analysis (V_CASED, V_CASES) — recursive call L_evala, no V_LOOKD/V_LOOKS
 * ========================================================================= */
L_op_V_CASED:
    mov  r8, [reng + ASM_ENG_CASE_ARITIES]
    mov  r10d, rn_d
    shr  r10d, 13                      /* table index i */
    lea  r10, [r10 + r10 * 2]          /* i * 3 */
    movzx r9d, word ptr [r8 + r10 * 8] /* m = case_arities[i].m (ASM_CASE_ARITY_SIZE == 24) */
    mov  r10, rstk
    sub  r10, rstack_ptr
    sar  r10, 3
    cmp  r9, r10                       /* need STACK_ABOVE(rstk) >= m + 1 */
    jge  L_evala_ret
    mov  r10, [rstack_ptr + r9 * 8]    /* TOP(m) = case redex */
    mov  rn, [r10 + 8]                 /* scrutinee = ARG(TOP(m)) */
    test rn_b, 2                       /* virtual -> fast path for nn == 0 */
    jnz  .Lcased_virt
    /* Fast peek for already-evaluated compact C_k_2, 1-field, or 2-field constructors */
    mov  r11, [rn]                     /* f1 = FUN(scrut) */
    test r11b, 1                       /* f1 bit0==1 -> compact C_k_2 or D_IND/etc. */
    jnz  .Lcased_data
    test r11b, 2                       /* f1 virtual -> fast path for nn == 1 */
    jnz  .Lcased_f1_virt
    mov  rdx, [r11]                    /* f2 = FUN(f1) */
    test dl, 1                         /* f1 is data (e.g. D_IND), not AP! */
    jnz  .Lcased_eval
    BRANCH_IF_NOT_CONSTR edx, 2, .Lcased_eval2
    /* Fast path nn == 2: scrut = AP(AP(V_CONSTR(k, 2), e0), e1), no call L_evala! */
    /* Keep scrut in r8, k in r9d, m in r10d (L_alloc1_slow preserves r8..r10!). */
    mov  r8, rn                        /* r8 = scrut (rooted at ARG(TOP(m))) */
    mov  r10d, r9d                     /* r10d = m */
    mov  r9d, edx
    shr  r9d, ASM_CONSTR_NCON_SHIFT
    and  r9d, ((1 << ASM_PTR_TAG_NCON_BITS) - 1) /* r9d = k */
    ALLOC1 CASED2                      /* rdi = p0 (L_alloc1_slow preserves r8..r10) */
    mov  rcx, [rstack_ptr + r9 * 8]
    mov  rn,  [rcx + 8]                /* fk */
    mov  r9,  [r8]                     /* f1 = FUN(scrut) */
    mov  r11, [r8 + 8]                 /* e1 = ARG(scrut) */
    mov  r9,  [r9 + 8]                 /* e0 = ARG(f1) */
    lea  rstack_ptr, [rstack_ptr + r10 * 8] /* points at TOP(m) = n */
    mov  r8,  [rstack_ptr]             /* n = case redex (stays at TOP(1)) */
    SETCELL rn,  r9,  rdi              /* p0 = (fk e0) */
    SETCELL rdi, r11, r8               /* n  = (p0 e1) */
    sub  rstack_ptr, 8
    mov  [rstack_ptr], rdi             /* TOP(0) = p0; total pop = (m + 1) - 2 */
    jmp  L_evala_top

.Lcased_data:
    cmp  r11, DATA_TAG_JIT
    jbe  .Lcased_eval                  /* D_IND / D_JIT / etc. -> call L_evala */
    mov  r10d, r9d                     /* r10 = redex offset = m */
    mov  r9, [rn + 8]                  /* e1 | k */
    and  r9d, 1                        /* r9 = fidx = k (0 or 1) */
.Lcase_compact2_apply:
    /* Shared compact C_k_2 arm dispatch:
     *   rn  = compact cell ptr (rooted at ARG(TOP(r10)))
     *   r9  = fidx (slot index of selected arm)
     *   r10 = slot index of case redex (m for V_CASED, m+1 for V_CASES) */
    mov  r8, rn                        /* preserve across ALLOC1 */
    ALLOC1 COMPACT2                    /* rdi = p0 (L_alloc1_slow preserves r8..r10) */
    mov  rcx, [rstack_ptr + r9 * 8]
    mov  rn,  [rcx + 8]                /* fk */
    mov  r9,  [r8]                     /* e0 | 1 */
    mov  r11, [r8 + 8]                 /* e1 | k */
    and  r9,  -2                       /* e0 */
    and  r11, -2                       /* e1 */
    lea  rstack_ptr, [rstack_ptr + r10 * 8] /* points at case redex n */
    mov  r8,  [rstack_ptr]             /* n = case redex (stays at TOP(1)) */
    SETCELL rn,  r9,  rdi              /* p0 = (fk e0) */
    SETCELL rdi, r11, r8               /* n  = (p0 e1) */
    sub  rstack_ptr, 8
    mov  [rstack_ptr], rdi             /* TOP(0) = p0 */
    jmp  L_evala_top

.Lcased_f1_virt:
    BRANCH_IF_NOT_CONSTR r11d, 1, .Lcased_eval1
    /* Fast path nn == 1: scrut = AP(V_CONSTR(k, 1), e0), no call L_evala! */
    shr  r11d, ASM_CONSTR_NCON_SHIFT
    and  r11d, ((1 << ASM_PTR_TAG_NCON_BITS) - 1) /* k */
    mov  rcx, [rn + 8]                 /* e0 = ARG(scrut) */
    mov  r8,  [rstack_ptr + r11 * 8]
    mov  rn,  [r8 + 8]                 /* fk */
    lea  rstack_ptr, [rstack_ptr + r9 * 8] /* POP(m): TOP(0) = case redex n */
    SETCELL rn, rcx, r10               /* n = (fk e0) */
    jmp  L_evala_top

.Lcased_virt:
    BRANCH_IF_NOT_CONSTR rn_d, 0, .Lcased_eval
    /* Fast path nn == 0: scrut = V_CONSTR(k, 0), no call L_evala! */
    mov  ecx, rn_d
    shr  ecx, ASM_CONSTR_NCON_SHIFT    /* k (top 8 bits known 0) */
    mov  r8,  [rstack_ptr + rcx * 8]
    mov  rn,  [r8 + 8]                 /* fk */
    lea  rstack_ptr, [rstack_ptr + r9 * 8 + 8] /* POP(m + 1) */
    SETCELL_IMM DATA_TAG_IND, rn, r10  /* SETIND(case redex, fk) */
    jmp  L_evala_top

.Lcased_eval1:
    mov  rdi, rn                       /* AP1 = scrut */
    mov  rn, r11                       /* f1 (virtual) */
    sub  rsp, 16
    mov  [rsp], r9
    call L_evala_pre1
    jmp  .Lcased_after_eval

.Lcased_eval:
    sub  rsp, 16
    mov  [rsp], r9                     /* save m across call L_evala */
    call L_evala
    jmp  .Lcased_after_eval

.Lcased_eval2:
    mov  rdi, rn                       /* AP1 = scrut */
    mov  rsi, r11                      /* AP2 = f1 */
    mov  rn, rdx                       /* f2 */
    sub  rsp, 16
    mov  [rsp], r9                     /* save m across call L_evala_pre2 */
    call L_evala_pre2

.Lcased_after_eval:
    mov  r10, [rsp]                    /* restore m in r10 */
    add  rsp, 16
    /* Real ptr -> compact C_0_2 / C_1_2; virtual -> V_CONSTR with spine */
    test rn_b, 2
    jz   .Lcased_after_compact2
    mov  ecx, rn_d
    shr  ecx, 2
    and  ecx, 0x7ff
    cmp  ecx, TAG_V_CONSTR
    jne  L_evala_err_constr
    mov  r11d, rn_d
    shr  r11d, 13
    and  r11d, 0x7ff                   /* k = constructor number */
    mov  r8d, rn_d
    shr  r8d, 24                       /* r8d = nn (field count) */
    lea  r9d, [r8d + r11d]             /* r9d = fidx = nn + k */
    lea  r10d, [r8d + r10d + 1]        /* r10d = npop = nn + m + 1 */
    jmp  L_evala_constr_apply

.Lcased_after_compact2:
    cmp  qword ptr [rn], DATA_TAG_JIT
    jbe  L_evala_err_constr
    mov  rcx, [rstack_ptr + r10 * 8]   /* TOP(m) = case redex */
    mov  [rcx + 8], rn                 /* root rn in ARG(TOP(m)) across ALLOC1 */
    mov  r9, [rn + 8]
    and  r9d, 1                        /* r9 = fidx = k */
    jmp  .Lcase_compact2_apply         /* r10 = redex offset = m */

/* Shared constructor-arm dispatch:
 *   r8d = nn (fields on TOP(0)..TOP(nn-1)), r9d = fidx, r10d = npop. */
L_evala_constr_apply:
    test r8d, r8d
    jnz  1f
    /* nn == 0: GOIND(ARG(TOP(fidx))) */
    mov  rcx, [rstack_ptr + r9 * 8]
    mov  rn,  [rcx + 8]                /* fk */
    lea  rstack_ptr, [rstack_ptr + r10 * 8]
    mov  rdx, [rstack_ptr - 8]         /* case redex */
    SETCELL_IMM DATA_TAG_IND, rn, rdx  /* SETIND(n, fk) */
    jmp  L_evala_top

1:  cmp  r8d, 1
    jne  2f
    /* nn == 1: GOAP(fk, e0) */
    mov  rcx, [rstack_ptr + r9 * 8]
    mov  rn,  [rcx + 8]                /* fk */
    mov  rdx, [rstack_ptr]             /* TOP(0) */
    mov  rdx, [rdx + 8]                /* e0 */
    lea  rstack_ptr, [rstack_ptr + r10 * 8 - 8] /* leave n at TOP(0) */
    mov  rcx, [rstack_ptr]             /* n */
    SETCELL rn, rdx, rcx               /* n = (fk e0) */
    jmp  L_evala_top

2:  cmp  r8d, 2
    jne  3f
    /* nn == 2: ALLOC1(p0); GOAP2(p0, fk, e0, e1) */
    ALLOC1 CONSTR2                     /* rdi = p0; L_alloc1_slow preserves r8..r10 */
    mov  rcx, [rstack_ptr + r9 * 8]
    mov  rn,  [rcx + 8]                /* fk */
    mov  rdx, [rstack_ptr]
    mov  r11, [rstack_ptr + 8]         /* TOP(0), TOP(1) */
    mov  rdx, [rdx + 8]                /* e0 */
    mov  r11, [r11 + 8]                /* e1 */
    lea  rstack_ptr, [rstack_ptr + r10 * 8 - 16] /* POP(npop - 2) */
    mov  rcx, [rstack_ptr + 8]         /* n = case redex (stays at TOP(1)) */
    SETCELL rn,  rdx, rdi              /* p0 = (fk e0) */
    SETCELL rdi, r11, rcx              /* n  = (p0 e1) */
    mov  [rstack_ptr], rdi             /* TOP(0) = p0 */
    jmp  L_evala_top

3:  /* nn >= 3: build fk e0 .. e{nn-2}, overwrite case redex with (fk' e{nn-1}) */
    lea  ecx, [r8d - 1]                /* count = nn - 1 */
    mov  rdx, rbump_end
    sub  rdx, rbump_ptr
    sar  rdx, 4                        /* (bump_end - bump_ptr) / 16 */
    cmp  rcx, rdx                      /* count > avail ? */
    jg   L_constr_alloc_slow
    mov  rdx, [rstack_ptr + r9 * 8]
    mov  rn,  [rdx + 8]                /* fk */
    xor  r11d, r11d                    /* i = 0 */
4:  mov  rdx, [rstack_ptr + r11 * 8]   /* TOP(i) */
    mov  rdx, [rdx + 8]                /* ARG(TOP(i)) */
    SETCELL rn, rdx, rbump_ptr         /* mk_ap_node(bump_ptr, fk, ei) */
    mov  rn, rbump_ptr
    add  rbump_ptr, ASM_NODE_SIZE
    inc  r11d
    cmp  r11d, ecx
    jb   4b
5:  mov  rdx, [rstack_ptr + rcx * 8]   /* TOP(nn - 1) */
    mov  rdx, [rdx + 8]                /* en = ARG(TOP(nn - 1)) */
    lea  rstack_ptr, [rstack_ptr + r10 * 8 - 8] /* leave n at TOP(0) */
    mov  r11, [rstack_ptr]             /* n = case redex */
    SETCELL rn, rdx, r11               /* n = (fk en) */
    jmp  L_evala_top

L_constr_alloc_slow:
    /* Call C ev_constr_alloc(eng, stack_ptr, bump_ptr, bump_end, fidx, nn) */
    sub  rsp, 16
    mov  [rsp], r8                     /* save nn */
    mov  [rsp + 8], r10                /* save npop */
    EV_SAVE
    mov  r11d, r8d                     /* nn */
    mov  r8d, r9d                      /* arg5: fidx */
    mov  r9d, r11d                     /* arg6: nn */
    mov  rdi, reng
    mov  rsi, rstack_ptr
    mov  rdx, rbump_ptr
    mov  rcx, rbump_end
    call SYM(ev_constr_alloc)          /* returns fk in rax (rn) */
    EV_LOAD
    mov  r8,  [rsp]
    mov  r10, [rsp + 8]
    add  rsp, 16
    lea  ecx, [r8d - 1]
    jmp  5b

L_op_V_CASES:
    mov  r8d, rn_d
    shr  r8d, 13                       /* table index i */
    mov  r9, [reng + ASM_ENG_CASE_ARITIES]
    lea  r10, [r8 + r8 * 2]            /* i * 3 */
    movzx r9d, word ptr [r9 + r10 * 8] /* m = case_arities[i].m */
    lea  r10d, [r9d + 1]               /* m + 1 */
    mov  r11, rstk
    sub  r11, rstack_ptr
    sar  r11, 3
    cmp  r10, r11                      /* need STACK_ABOVE(rstk) >= m + 2 */
    jge  L_evala_ret
    mov  r11, [rstack_ptr + r10 * 8]   /* TOP(m + 1) = case redex */
    mov  rn, [r11 + 8]                 /* scrutinee */
    sub  rsp, 16
    mov  [rsp], r8                     /* save table index i (realloc-safe!) */
    call L_evala
    mov  r8, [rsp]                     /* restore index i */
    add  rsp, 16
    test rn_b, 2
    jz   .Lcases_compact2
    mov  ecx, rn_d
    shr  ecx, 2
    and  ecx, 0x7ff
    cmp  ecx, TAG_V_CONSTR
    jne  L_evala_err_constr
    mov  edx, rn_d
    shr  edx, 13
    and  edx, 0x7ff                    /* edx = k */
    mov  r11d, rn_d
    shr  r11d, 24                      /* r11d = nn */
    /* Reload c = &eng->case_arities[i] */
    mov  r9, [reng + ASM_ENG_CASE_ARITIES]
    lea  r8, [r8 + r8 * 2]
    lea  r9, [r9 + r8 * 8]             /* c = &case_arities[i] */
    movzx edi, word ptr [r9 + ASM_CASE_ARITY_M] /* hi = c->m */
    mov  rsi, [r9 + ASM_CASE_ARITY_TAGS]        /* c->tags */
    lea  r10d, [r11d + edi + 2]        /* npop = nn + m + 2 */
    xor  ecx, ecx                      /* lo = 0 */
1:  cmp  ecx, edi                      /* lo >= hi ? */
    jge  3f                            /* not found -> default arm */
    lea  r8d, [ecx + edi]
    shr  r8d, 1                        /* mid = (lo + hi) / 2 */
    movzx r9d, word ptr [rsi + r8 * 2] /* ki = c->tags[mid] */
    cmp  r9d, edx
    je   2f
    jl   4f
    mov  edi, r8d                      /* hi = mid */
    jmp  1b
4:  lea  ecx, [r8d + 1]                /* lo = mid + 1 */
    jmp  1b
2:  lea  r9d, [r11d + r8d + 1]         /* fidx = nn + 1 + mid */
    mov  r8d, r11d                     /* r8d = nn */
    jmp  L_evala_constr_apply
3:  /* Default arm at TOP(nn), takes 0 arguments */
    mov  rcx, [rstack_ptr + r11 * 8]
    mov  rn,  [rcx + 8]                /* fk = ARG(TOP(nn)) */
    lea  rstack_ptr, [rstack_ptr + r10 * 8]
    mov  rdx, [rstack_ptr - 8]         /* case redex */
    SETCELL_IMM DATA_TAG_IND, rn, rdx  /* SETIND(n, fk) */
    jmp  L_evala_top

.Lcases_compact2:
    cmp  qword ptr [rn], DATA_TAG_JIT
    jbe  L_evala_err_constr
    mov  rdx, [rn + 8]
    and  edx, 1                        /* edx = k (0 or 1) */
    mov  r9, [reng + ASM_ENG_CASE_ARITIES]
    lea  r8, [r8 + r8 * 2]
    lea  r9, [r9 + r8 * 8]             /* c = &case_arities[i] */
    movzx edi, word ptr [r9 + ASM_CASE_ARITY_M] /* hi = c->m */
    mov  rsi, [r9 + ASM_CASE_ARITY_TAGS]        /* c->tags */
    lea  r10d, [edi + 1]               /* r10 = redex offset = m + 1 */
    xor  ecx, ecx                      /* lo = 0 */
5:  cmp  ecx, edi                      /* lo >= hi ? */
    jge  8f                            /* not found -> default arm */
    lea  r8d, [ecx + edi]
    shr  r8d, 1                        /* mid = (lo + hi) / 2 */
    movzx r9d, word ptr [rsi + r8 * 2] /* ki = c->tags[mid] */
    cmp  r9d, edx
    je   7f
    jl   6f
    mov  edi, r8d                      /* hi = mid */
    jmp  5b
6:  lea  ecx, [r8d + 1]                /* lo = mid + 1 */
    jmp  5b
7:  /* Found at mid: root rn in ARG(TOP(m+1)), fidx = 1 + mid, redex offset = m+1 */
    mov  rcx, [rstack_ptr + r10 * 8]
    mov  [rcx + 8], rn
    lea  r9d, [r8d + 1]                /* r9 = fidx = 1 + mid */
    jmp  .Lcase_compact2_apply         /* r10 = m + 1 */
8:  /* Default arm at TOP(0), npop = m + 2 */
    mov  rcx, [rstack_ptr]
    mov  rn,  [rcx + 8]                /* fk = ARG(TOP(0)) */
    lea  rstack_ptr, [rstack_ptr + r10 * 8 + 8] /* POP(m + 2) */
    mov  rdx, [rstack_ptr - 8]         /* case redex */
    SETCELL_IMM DATA_TAG_IND, rn, rdx  /* SETIND(n, fk) */
    jmp  L_evala_top

/* =========================================================================
 * Strict binary & unary argument helpers for Int, Int64, Float and Double
 * ========================================================================= */

/* L_eval_<name>, for arguments x and y with data tags xtag and ytag:
 *   Checks 2 args (else discards helper ret_pc and returns via L_evala_ret, preserving rn).
 *   Evaluates y = ARG(TOP(1)) then x = ARG(TOP(0)) to data nodes, pops 2.
 *   Returns: rax = n (redex), r8 = xu, rcx = yu (the raw 64-bit words;
 *   the upper half of a Float is undefined). */
.macro DEF_EVAL_BIN name, xtag, ytag
L_eval_\name:
    lea  rcx, [rstack_ptr + 2 * 8]
    cmp  rstk, rcx
    jb   L_evala_ret_from_helper
    /* Fast path: both operands already evaluated */
    mov  r10, [rstack_ptr]             /* TOP(0) */
    mov  r9,  [rstack_ptr + 8]         /* n = TOP(1) */
    mov  rcx, [r9 + 8]                 /* y = ARG(TOP(1)) */
    test cl, 2
    jnz  L_eval_\name\()_slow_y
    cmp  qword ptr [rcx], ASM_MK_DATA_TAG(\ytag)
    jne  L_eval_\name\()_slow_y
    mov  r8,  [r10 + 8]                /* x = ARG(TOP(0)) */
    test r8b, 2
    jnz  L_eval_\name\()_slow_x
    cmp  qword ptr [r8], ASM_MK_DATA_TAG(\xtag)
    jne  L_eval_\name\()_slow_x
    mov  r8,  [r8 + 8]                 /* xu */
    mov  rcx, [rcx + 8]                /* yu */
    add  rstack_ptr, 16                /* POP(2) */
    mov  rax, r9                       /* n */
    ret

L_eval_\name\()_slow_x:
    /* y (rcx) is already verified; evaluate only x (r8).
     * Entry rsp % 16 == 8; push yu -> rsp % 16 == 0 before call L_evala. */
    push qword ptr [rcx + 8]           /* unbox & save yu (GC-safe on C stack!) */
    mov  rn, r8
    call L_evala
    test rn_b, 2
    jnz  L_evala_err_\name\()0
    cmp  qword ptr [rn], ASM_MK_DATA_TAG(\xtag)
    jne  L_evala_err_\name\()0
    mov  r8, [rn + 8]                  /* xu */
    pop  rcx                           /* restore yu */
    mov  rax, [rstack_ptr + 8]         /* reload redex n (GC-safe!) */
    add  rstack_ptr, 16                /* POP(2) */
    ret

L_eval_\name\()_slow_y:
    /* Evaluate second arg y (already in rcx), then x = ARG(TOP(0)).
     * Entry rsp % 16 == 8; sub rsp, 8 -> rsp % 16 == 0 before call L_evala. */
    sub  rsp, 8
    mov  rn, rcx
    call L_evala
    test rn_b, 2
    jnz  L_evala_err_\name\()1
    cmp  qword ptr [rn], ASM_MK_DATA_TAG(\ytag)
    jne  L_evala_err_\name\()1
    mov  rcx, [rn + 8]                 /* unbox yu (GC-safe on C stack!) */
    mov  [rsp], rcx
    mov  r10, [rstack_ptr]             /* reload TOP(0) after GC */
    mov  rn, [r10 + 8]                 /* x */
    test rn_b, 2
    jnz  3f
    cmp  qword ptr [rn], ASM_MK_DATA_TAG(\xtag)
    je   4f
3:  call L_evala
    test rn_b, 2
    jnz  L_evala_err_\name\()0
    cmp  qword ptr [rn], ASM_MK_DATA_TAG(\xtag)
    jne  L_evala_err_\name\()0
4:  mov  r8, [rn + 8]                  /* unbox xu */
    pop  rcx                           /* restore yu */
    mov  rax, [rstack_ptr + 8]         /* reload redex n (GC-safe!) */
    add  rstack_ptr, 16                /* POP(2) */
    ret
.endm

/* The same for one argument:
 *   Checks 1 arg (else discards helper ret_pc and returns via L_evala_ret).
 *   Evaluates x = ARG(TOP(0)) to a data node, pops 1.
 *   Returns: rax = n (redex), r8 = xu. */
.macro DEF_EVAL_UN name, xtag
L_eval_\name:
    lea  rcx, [rstack_ptr + 8]
    cmp  rstk, rcx
    jb   L_evala_ret_from_helper
    mov  r9, [rstack_ptr]              /* n = TOP(0) */
    mov  r8, [r9 + 8]                  /* x = ARG(TOP(0)) */
    test r8b, 2
    jnz  L_eval_\name\()_slow
    cmp  qword ptr [r8], ASM_MK_DATA_TAG(\xtag)
    jne  L_eval_\name\()_slow
    mov  r8, [r8 + 8]                  /* xu */
    add  rstack_ptr, 8                 /* POP(1) */
    mov  rax, r9                       /* n */
    ret

L_eval_\name\()_slow:
    sub  rsp, 8                        /* align rsp % 16 == 0 before call L_evala */
    mov  rn, r8
    call L_evala
    test rn_b, 2
    jnz  L_evala_err_\name\()0
    cmp  qword ptr [rn], ASM_MK_DATA_TAG(\xtag)
    jne  L_evala_err_\name\()0
    mov  r8, [rn + 8]                  /* xu */
    add  rsp, 8
    mov  rax, [rstack_ptr]             /* n = TOP(0) */
    add  rstack_ptr, 8                 /* POP(1) */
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

/* Shared Bool / Ordering return:
 *   Inputs: rax = n (redex), r8d = 0 (False/LT), 1 (True/EQ), or 2 (GT).
 *   SETIND(n, combConstr(r8d)); return V_CONSTR directly! */
L_evala_gobool:
    shl  r8d, 13
    or   r8d, COMB_CONSTR0
    SETCELL_IMM DATA_TAG_IND, r8, rax
    mov  rn, r8
    EVALA_RET

/* =========================================================================
 * Strict Int and Int64 binary & unary operations (30 binops + 6 unops each)
 * ========================================================================= */
.macro DEF_ARITH_OP name, insn, bin, ty
L_op_\name:
    call L_eval_\bin
    \insn r8, rcx
    SETCELL_IMM ASM_MK_DATA_TAG(\ty), r8, rax
    EVALA_RET
.endm

.macro DEF_SHIFT_OP name, insn, bin, ty
L_op_\name:
    call L_eval_\bin
    \insn r8, cl
    SETCELL_IMM ASM_MK_DATA_TAG(\ty), r8, rax
    EVALA_RET
.endm

.macro DEF_CMP_OP name, setcc, bin
L_op_\name:
    call L_eval_\bin
    cmp  r8, rcx
    \setcc dl
    movzx r8d, dl
    jmp  L_evala_gobool
.endm

.macro DEF_UNINT_OP name, insn, un, ty
L_op_\name:
    call L_eval_\un
    \insn r8
    SETCELL_IMM ASM_MK_DATA_TAG(\ty), r8, rax
    EVALA_RET
.endm

/* All the operations of an integer type: the argument helpers for the binary
 * operations, the shifts, and the unary operations, the data tag of the
 * result, and the suffix of the T_ names. */
.macro DEF_INT_OPS bin, sh, un, ty, sfx
DEF_ARITH_OP T_ADD\sfx, add, \bin, \ty
DEF_ARITH_OP T_SUB\sfx, sub, \bin, \ty
DEF_ARITH_OP T_MUL\sfx, imul, \bin, \ty

L_op_T_SUBR\sfx:
    call L_eval_\bin
    sub  rcx, r8
    SETCELL_IMM ASM_MK_DATA_TAG(\ty), rcx, rax
    EVALA_RET

L_op_T_QUOT\sfx:
    call L_eval_\bin
    test rcx, rcx
    jz   L_evala_raise_div0
    mov  rdi, rax                      /* save redex n */
    movabs rdx, 0x8000000000000000
    cmp  r8, rdx
    jne  1f
    cmp  rcx, -1
    je   L_evala_raise_ovf
1:  mov  rax, r8
    cqo
    idiv rcx
    SETCELL_IMM ASM_MK_DATA_TAG(\ty), rax, rdi
    mov  rn, rdi
    EVALA_RET

L_op_T_REM\sfx:
    call L_eval_\bin
    test rcx, rcx
    jz   L_evala_raise_div0
    cmp  rcx, -1
    je   1f                            /* avoid SIGFPE on INT64_MIN % -1 */
    mov  rdi, rax                      /* save redex n */
    mov  rax, r8
    cqo
    idiv rcx
    SETCELL_IMM ASM_MK_DATA_TAG(\ty), rdx, rdi
    mov  rn, rdi
    EVALA_RET
1:  mov  qword ptr [rax], ASM_MK_DATA_TAG(\ty)
    mov  qword ptr [rax + 8], 0
    EVALA_RET

L_op_T_UQUOT\sfx:
    call L_eval_\bin
    test rcx, rcx
    jz   L_evala_raise_div0
    mov  rdi, rax                      /* save redex n */
    mov  rax, r8
    xor  edx, edx
    div  rcx
    SETCELL_IMM ASM_MK_DATA_TAG(\ty), rax, rdi
    mov  rn, rdi
    EVALA_RET

L_op_T_UREM\sfx:
    call L_eval_\bin
    test rcx, rcx
    jz   L_evala_raise_div0
    mov  rdi, rax                      /* save redex n */
    mov  rax, r8
    xor  edx, edx
    div  rcx
    SETCELL_IMM ASM_MK_DATA_TAG(\ty), rdx, rdi
    mov  rn, rdi
    EVALA_RET

DEF_ARITH_OP T_AND\sfx, and, \bin, \ty
DEF_ARITH_OP T_OR\sfx, or, \bin, \ty
DEF_ARITH_OP T_XOR\sfx, xor, \bin, \ty

DEF_SHIFT_OP T_SHL\sfx, shl, \sh, \ty
DEF_SHIFT_OP T_SHR\sfx, shr, \sh, \ty
DEF_SHIFT_OP T_ASHR\sfx, sar, \sh, \ty

DEF_CMP_OP T_EQ\sfx, sete, \bin
DEF_CMP_OP T_NE\sfx, setne, \bin
DEF_CMP_OP T_LT\sfx, setl, \bin
DEF_CMP_OP T_LE\sfx, setle, \bin
DEF_CMP_OP T_GT\sfx, setg, \bin
DEF_CMP_OP T_GE\sfx, setge, \bin
DEF_CMP_OP T_ULT\sfx, setb, \bin
DEF_CMP_OP T_ULE\sfx, setbe, \bin
DEF_CMP_OP T_UGT\sfx, seta, \bin
DEF_CMP_OP T_UGE\sfx, setae, \bin

L_op_T_ICMP\sfx:
    call L_eval_\bin
    cmp  r8, rcx
    setg dl
    setl cl
    movzx r8d, dl
    movzx ecx, cl
    sub  r8d, ecx
    inc  r8d                           /* 0 if <, 1 if ==, 2 if > */
    jmp  L_evala_gobool

L_op_T_UCMP\sfx:
    call L_eval_\bin
    cmp  r8, rcx
    seta dl
    setb cl
    movzx r8d, dl
    movzx ecx, cl
    sub  r8d, ecx
    inc  r8d                           /* 0 if <, 1 if ==, 2 if > */
    jmp  L_evala_gobool

DEF_UNINT_OP T_NEG\sfx, neg, \un, \ty
DEF_UNINT_OP T_INV\sfx, not, \un, \ty

L_op_T_POPCOUNT\sfx:
    call L_eval_\un
#if defined(__POPCNT__)
    popcnt r8, r8
#else
    mov  rdx, r8
    shr  rdx, 1
    movabs rcx, 0x5555555555555555
    and  rdx, rcx
    sub  r8, rdx
    movabs rcx, 0x3333333333333333
    mov  rdx, r8
    and  r8, rcx
    shr  rdx, 2
    and  rdx, rcx
    add  r8, rdx
    mov  rdx, r8
    shr  rdx, 4
    add  r8, rdx
    movabs rcx, 0x0f0f0f0f0f0f0f0f
    and  r8, rcx
    movabs rcx, 0x0101010101010101
    imul r8, rcx
    shr  r8, 56
#endif
    SETCELL_IMM DATA_TAG_INT, r8, rax
    EVALA_RET

L_op_T_CLZ\sfx:
    call L_eval_\un
    test r8, r8
    jz   1f
    bsr  r8, r8
    xor  r8, 63
    SETCELL_IMM DATA_TAG_INT, r8, rax
    EVALA_RET
1:  mov  qword ptr [rax], DATA_TAG_INT
    mov  qword ptr [rax + 8], 64
    EVALA_RET

L_op_T_CTZ\sfx:
    call L_eval_\un
    test r8, r8
    jz   1f
    bsf  r8, r8
    SETCELL_IMM DATA_TAG_INT, r8, rax
    EVALA_RET
1:  mov  qword ptr [rax], DATA_TAG_INT
    mov  qword ptr [rax + 8], 64
    EVALA_RET
.endm

DEF_INT_OPS binint,   binint,  unint,   TAG_D_INT
DEF_INT_OPS binint64, shint64, unint64, TAG_D_INT64, 64

/* =========================================================================
 * Strict Float and Double operations (10 binops + 1 unop each)
 * ========================================================================= */
.macro DEF_FP_ARITH_OP name, insn, bin, ty
L_op_\name:
    call L_eval_\bin
    movq xmm0, r8
    movq xmm1, rcx
    \insn xmm0, xmm1
    movq r8, xmm0
    SETCELL_IMM ASM_MK_DATA_TAG(\ty), r8, rax
    EVALA_RET
.endm

/* The carry flag is set when an operand is a NaN, so < and <= swap the
 * operands and use seta and setae as well. */
.macro DEF_FP_CMP_OP name, insn, a, b, setcc, bin
L_op_\name:
    call L_eval_\bin
    movq xmm0, r8
    movq xmm1, rcx
    \insn \a, \b
    \setcc dl
    movzx r8d, dl
    jmp  L_evala_gobool
.endm

.macro DEF_FP_OPS p, s, bin, un, ty, signbit
DEF_FP_ARITH_OP T_\p\()ADD, add\s, \bin, \ty
DEF_FP_ARITH_OP T_\p\()SUB, sub\s, \bin, \ty
DEF_FP_ARITH_OP T_\p\()MUL, mul\s, \bin, \ty
DEF_FP_ARITH_OP T_\p\()DIV, div\s, \bin, \ty

L_op_T_\p\()NEG:
    call L_eval_\un
    btc  r8, \signbit
    SETCELL_IMM ASM_MK_DATA_TAG(\ty), r8, rax
    EVALA_RET

DEF_FP_CMP_OP T_\p\()LT, ucomi\s, xmm1, xmm0, seta,  \bin
DEF_FP_CMP_OP T_\p\()LE, ucomi\s, xmm1, xmm0, setae, \bin
DEF_FP_CMP_OP T_\p\()GT, ucomi\s, xmm0, xmm1, seta,  \bin
DEF_FP_CMP_OP T_\p\()GE, ucomi\s, xmm0, xmm1, setae, \bin

L_op_T_\p\()EQ:
    call L_eval_\bin
    movq xmm0, r8
    movq xmm1, rcx
    ucomi\s xmm0, xmm1
    setnp dl                           /* false for a NaN */
    sete cl
    and  dl, cl
    movzx r8d, dl
    jmp  L_evala_gobool

L_op_T_\p\()NE:
    call L_eval_\bin
    movq xmm0, r8
    movq xmm1, rcx
    ucomi\s xmm0, xmm1
    setp dl                            /* true for a NaN */
    setne cl
    or   dl, cl
    movzx r8d, dl
    jmp  L_evala_gobool
.endm

DEF_FP_OPS F, ss, binflt, unflt, TAG_D_FLT32, 31
DEF_FP_OPS D, sd, bindbl, undbl, TAG_D_DBL,   63

/* =========================================================================
 * Strict ByteString comparisons (bs==, bs/=, bs<, bs<=, bs>, bs>=, bscmp)
 * ========================================================================= */

/* L_eval_binbs:
 *   Checks 2 args (else discards helper ret_pc and returns via L_evala_ret, preserving rn).
 *   Evaluates y = ARG(TOP(1)) then x = ARG(TOP(0)) to D_FORPTR (FP_BSTR), pops 2.
 *   Returns: rax = n (redex), r8 = len_x, r9 = len_y, r10 = ptr_x, r11 = ptr_y. */
L_eval_binbs:
    lea  rcx, [rstack_ptr + 2 * 8]
    cmp  rstk, rcx
    jb   L_evala_ret_from_helper
    mov  r10, [rstack_ptr]             /* TOP(0) */
    mov  r9,  [rstack_ptr + 8]         /* n = TOP(1) */
    mov  rcx, [r9 + 8]                 /* y = ARG(TOP(1)) */
    test cl, 2
    jnz  L_eval_binbs_slow_y
    cmp  qword ptr [rcx], DATA_TAG_FORPTR
    jne  L_eval_binbs_slow_y
    mov  r8,  [r10 + 8]                /* x = ARG(TOP(0)) */
    test r8b, 2
    jnz  L_eval_binbs_slow_x
    cmp  qword ptr [r8], DATA_TAG_FORPTR
    jne  L_eval_binbs_slow_x
    mov  r8,  [r8 + 8]                 /* fp_x */
    mov  rcx, [rcx + 8]                /* fp_y */
    mov  rdx, [r8 + ASM_FORPTR_FINALIZER]
    cmp  dword ptr [rdx + ASM_FINAL_FPTYPE], ASM_FP_BSTR
    jne  L_evala_err_binbs0
    mov  rdx, [rcx + ASM_FORPTR_FINALIZER]
    cmp  dword ptr [rdx + ASM_FINAL_FPTYPE], ASM_FP_BSTR
    jne  L_evala_err_binbs1
    mov  rax, r9                       /* n */
    add  rstack_ptr, 16                /* POP(2) */
    mov  r10, [r8 + ASM_FORPTR_BS_ARRAY]
    mov  r8,  [r8 + ASM_FORPTR_BS_SIZE]
    mov  r11, [rcx + ASM_FORPTR_BS_ARRAY]
    mov  r9,  [rcx + ASM_FORPTR_BS_SIZE]
    ret

L_eval_binbs_slow_x:
    /* y (rcx) is verified D_FORPTR; verify FP_BSTR, save fp_y across call L_evala(x) */
    mov  rcx, [rcx + 8]                /* fp_y (rooted via TOP(1) on rstack_ptr) */
    mov  rdx, [rcx + ASM_FORPTR_FINALIZER]
    cmp  dword ptr [rdx + ASM_FINAL_FPTYPE], ASM_FP_BSTR
    jne  L_evala_err_binbs1
    push rcx                           /* rsp % 16 == 0 */
    mov  rn, r8                        /* x */
    call L_evala
    test rn_b, 2
    jnz  L_evala_err_binbs0
    cmp  qword ptr [rn], DATA_TAG_FORPTR
    jne  L_evala_err_binbs0
    mov  r8, [rn + 8]                  /* fp_x */
    mov  rdx, [r8 + ASM_FORPTR_FINALIZER]
    cmp  dword ptr [rdx + ASM_FINAL_FPTYPE], ASM_FP_BSTR
    jne  L_evala_err_binbs0
    pop  rcx                           /* fp_y */
    mov  rax, [rstack_ptr + 8]         /* reload redex n (GC-safe) */
    add  rstack_ptr, 16                /* POP(2) */
    mov  r10, [r8 + ASM_FORPTR_BS_ARRAY]
    mov  r8,  [r8 + ASM_FORPTR_BS_SIZE]
    mov  r11, [rcx + ASM_FORPTR_BS_ARRAY]
    mov  r9,  [rcx + ASM_FORPTR_BS_SIZE]
    ret

L_eval_binbs_slow_y:
    /* Evaluate y (rcx), then x = ARG(TOP(0)) */
    sub  rsp, 8                        /* rsp % 16 == 0 */
    mov  rn, rcx
    call L_evala
    test rn_b, 2
    jnz  L_evala_err_binbs1
    cmp  qword ptr [rn], DATA_TAG_FORPTR
    jne  L_evala_err_binbs1
    mov  rcx, [rn + 8]                 /* fp_y (rooted via TOP(1) on rstack_ptr) */
    mov  rdx, [rcx + ASM_FORPTR_FINALIZER]
    cmp  dword ptr [rdx + ASM_FINAL_FPTYPE], ASM_FP_BSTR
    jne  L_evala_err_binbs1
    mov  [rsp], rcx
    mov  r10, [rstack_ptr]             /* reload TOP(0) after GC */
    mov  rn, [r10 + 8]                 /* x */
    test rn_b, 2
    jnz  3f
    cmp  qword ptr [rn], DATA_TAG_FORPTR
    je   4f
3:  call L_evala
    test rn_b, 2
    jnz  L_evala_err_binbs0
    cmp  qword ptr [rn], DATA_TAG_FORPTR
    jne  L_evala_err_binbs0
4:  mov  r8, [rn + 8]                  /* fp_x */
    mov  rdx, [r8 + ASM_FORPTR_FINALIZER]
    cmp  dword ptr [rdx + ASM_FINAL_FPTYPE], ASM_FP_BSTR
    jne  L_evala_err_binbs0
    pop  rcx                           /* fp_y */
    mov  rax, [rstack_ptr + 8]         /* reload redex n */
    add  rstack_ptr, 16                /* POP(2) */
    mov  r10, [r8 + ASM_FORPTR_BS_ARRAY]
    mov  r8,  [r8 + ASM_FORPTR_BS_SIZE]
    mov  r11, [rcx + ASM_FORPTR_BS_ARRAY]
    mov  r9,  [rcx + ASM_FORPTR_BS_SIZE]
    ret

/* bs== and bs/= */
L_op_T_BSNE:
    call L_eval_binbs
    mov  edi, 1                        /* invert result */
    jmp  L_bseq_body

L_op_T_BSEQ:
    call L_eval_binbs
    xor  edi, edi
L_bseq_body:
    cmp  r8, r9                        /* len_x == len_y? */
    jne  .Lbseq_false
    cmp  r10, r11                      /* ptr_x == ptr_y? */
    je   .Lbseq_true
    cmp  r8, 8
    jb   .Lbseq_lt8
    je   2f
1:  mov  rcx, [r10]
    cmp  rcx, [r11]
    jne  .Lbseq_false
    add  r10, 8
    add  r11, 8
    sub  r8, 8
    cmp  r8, 8
    ja   1b
2:  sub  r8, 8
    mov  rcx, [r10 + r8]
    cmp  rcx, [r11 + r8]
    jne  .Lbseq_false
.Lbseq_true:
    mov  r8d, edi
    xor  r8d, 1                        /* 1 for BSEQ, 0 for BSNE */
    jmp  L_evala_gobool
.Lbseq_lt8:
    cmp  r8, 4
    jb   .Lbseq_lt4
    mov  ecx, [r10]
    xor  ecx, [r11]
    sub  r8, 4
    mov  edx, [r10 + r8]
    xor  edx, [r11 + r8]
    or   ecx, edx
    jz   .Lbseq_true
.Lbseq_false:
    mov  r8d, edi                      /* 0 for BSEQ, 1 for BSNE */
    jmp  L_evala_gobool
.Lbseq_lt4:
    test r8, r8
    jz   .Lbseq_true                   /* len == 0 */
    lea  r9, [r8 - 1]                  /* len - 1 */
    shr  r8, 1                         /* len >> 1 */
    movzx ecx, byte ptr [r10]
    movzx edx, byte ptr [r11]
    xor  ecx, edx
    movzx esi, byte ptr [r10 + r8]
    movzx edx, byte ptr [r11 + r8]
    xor  esi, edx
    or   ecx, esi
    movzx esi, byte ptr [r10 + r9]
    movzx edx, byte ptr [r11 + r9]
    xor  esi, edx
    or   ecx, esi
    jz   .Lbseq_true
    mov  r8d, edi
    jmp  L_evala_gobool

/* Shared lexicographical compare core:
 *   Inputs: r8 = len_x, r9 = len_y, r10 = ptr_x, r11 = ptr_y.
 *   Output: unsigned flags (jb => LT, je => EQ, ja => GT); preserves rax. */
L_bscmp_core:
    cmp  r10, r11                      /* ptr_x == ptr_y -> compare lengths */
    je   .Lbscmp_len
    mov  rsi, r9
    cmp  r8, r9
    cmovb rsi, r8                      /* rsi = min_len = min(len_x, len_y) */
    cmp  rsi, 8
    jb   .Lbscmp_lt8
    je   2f
1:  mov  rcx, [r10]
    mov  rdx, [r11]
    cmp  rcx, rdx
    jne  .Lbscmp_diff8
    add  r10, 8
    add  r11, 8
    sub  rsi, 8
    cmp  rsi, 8
    ja   1b
2:  sub  rsi, 8
    mov  rcx, [r10 + rsi]
    mov  rdx, [r11 + rsi]
    cmp  rcx, rdx
    jne  .Lbscmp_diff8
.Lbscmp_len:
    cmp  r8, r9
    ret
.Lbscmp_diff8:
    bswap rcx                          /* byte-swap to big-endian for unsigned cmp */
    bswap rdx
    cmp  rcx, rdx
    ret
.Lbscmp_lt8:
    cmp  rsi, 4
    jb   .Lbscmp_lt4
    mov  ecx, [r10]
    mov  edx, [r11]
    cmp  ecx, edx
    jne  .Lbscmp_diff4
    sub  rsi, 4
    mov  ecx, [r10 + rsi]
    mov  edx, [r11 + rsi]
    cmp  ecx, edx
    je   .Lbscmp_len
.Lbscmp_diff4:
    bswap ecx
    bswap edx
    cmp  ecx, edx
    ret
.Lbscmp_lt4:
    test rsi, rsi
    jz   .Lbscmp_len
3:  movzx ecx, byte ptr [r10]
    movzx edx, byte ptr [r11]
    cmp  ecx, edx
    jne  .Lbscmp_ret
    inc  r10
    inc  r11
    dec  rsi
    jnz  3b
    cmp  r8, r9
.Lbscmp_ret:
    ret

.macro DEF_BSCMP_OP name, setcc
L_op_\name:
    call L_eval_binbs
    call L_bscmp_core
    \setcc dl
    movzx r8d, dl
    jmp  L_evala_gobool
.endm

DEF_BSCMP_OP T_BSLT, setb
DEF_BSCMP_OP T_BSLE, setbe
DEF_BSCMP_OP T_BSGT, seta
DEF_BSCMP_OP T_BSGE, setae

L_op_T_BSCMP:
    call L_eval_binbs
    call L_bscmp_core
    seta dl
    setb cl
    movzx r8d, dl
    movzx ecx, cl
    sub  r8d, ecx
    inc  r8d                           /* 0 if <, 1 if ==, 2 if > */
    jmp  L_evala_gobool

/* bs++ and bs++.: the C function overwrites the redex and returns it. */
.macro DEF_BSAPPEND_OP name, fn
L_op_\name:
    call L_eval_binbs
    EV_SAVE
    mov  rdi, reng
    mov  rsi, rax                      /* n */
    mov  rdx, r8                       /* len_x */
    mov  rcx, r9                       /* len_y */
    mov  r8,  r10                      /* ptr_x */
    mov  r9,  r11                      /* ptr_y */
    call SYM(\fn)
    EV_LOAD
    EVALA_RET
.endm

DEF_BSAPPEND_OP T_BSAPPEND,    evala_bsappend
DEF_BSAPPEND_OP T_BSAPPENDDOT, evala_bsappenddot

/* =========================================================================
 * Cold C-call trampolines, JIT helpers & error handlers
 * ========================================================================= */
/* The slice ran out: slice_end(eng, n) takes a sample of n, or yields
 * (rooting n across any GC in yield and returning the updated n in rax). */
L_evala_yield:
    EV_SAVE
    mov  rsi, rn
    mov  rdi, reng
    call SYM(slice_end)
    EV_LOAD
    jmp  L_evala_unwind

/* The same from a JIT loop without checkpointing (legacy helper slot 7). */
L_jit_yield:
    sub  rsp, 8                        /* entry rsp % 16 == 8 -> align to 16 */
    EV_SAVE
    mov  rdi, reng
    xor  esi, esi                      /* NIL_NODEPTR */
    call SYM(slice_end)
    EV_LOAD
    add  rsp, 8
    ret

/* JIT-to-L_evala entry (helper 11):
 *   JIT call site reserved 32 bytes (+16..+47) with `sub rsp, 32` (rsp % 16 == 0)
 *   and then executed `call rsi` (pushing jf_ret_pc at +8; rsp % 16 == 8).
 *   We push rstk at +0 (restoring rsp % 16 == 0), fill +16..+40, link
 *   eng->jit_frame_top, set rstk = rstack_ptr, and jump straight to L_evala_top
 *   so EVALA_RET returns directly to the JIT caller (single call/ret, no RSB doubling). */
L_jit_evala:
    push rstk                                  /* +0: saved_rstk, +8: jf_ret_pc */
    mov  r10, [reng + ASM_ENG_JIT_FRAME_TOP]
    mov  [rsp + ASM_JIT_FRAME_PREV], r10       /* +16: jf_prev */
    mov  [rsp + ASM_JIT_FRAME_STK], rstack_ptr /* +32: jf_stk */
    mov  [rsp + ASM_JIT_FRAME_ARG], rn         /* +40: jf_arg (= c) */
    mov  [reng + ASM_ENG_JIT_FRAME_TOP], rsp
    mov  rstk, rstack_ptr
    jmp  L_evala_top

/* Yield from a JIT self-loop (helper 12):
 *   Links a 48-byte struct jit_frame with jf_arg = NIL so resched() checkpoints
 *   the loop redex and any outer JIT frames, while keeping call/ret RSB-paired. */
L_jit_yield_loop:
    mov  rcx, [rsp]                            /* copy jf_ret_pc without disturbing [rsp] */
    sub  rsp, 56                               /* 48B frame + 8B pad; rsp % 16 == 0 */
    lea  r9, [reng + ASM_ENG_JIT_FRAME_TOP]
    mov  r10, [r9]
    mov  [rsp + ASM_JIT_FRAME_SAVED_RSTK], rstk
    mov  [rsp + ASM_JIT_FRAME_RET_PC], rcx
    mov  [rsp + ASM_JIT_FRAME_PREV], r10
    mov  [rsp + ASM_JIT_FRAME_TOP_ADDR], r9
    mov  [rsp + ASM_JIT_FRAME_STK], rstack_ptr
    mov  qword ptr [rsp + ASM_JIT_FRAME_ARG], 0 /* NIL_NODEPTR */
    mov  [r9], rsp
    EV_SAVE
    mov  rdi, reng
    xor  esi, esi                              /* NIL_NODEPTR */
    call SYM(slice_end)
    EV_LOAD
    mov  r10, [rsp + ASM_JIT_FRAME_PREV]
    mov  [reng + ASM_ENG_JIT_FRAME_TOP], r10
    add  rsp, 56
    ret

/* Shared continuation resume entry for checkpointed JIT frames.
 * Entered from L_evala_data with rax = knode, rdi = struct jit_desc *kjd, rsp % 16 == 0. */
    .globl SYM(L_jit_resume)
SYM(L_jit_resume):
    mov  ecx, [rdi + ASM_JIT_DESC_AUX1]        /* max_push */
    shl  rcx, 3
    mov  rdx, rstack_ptr
    sub  rdx, rcx
    cmp  rdx, rstack_limit
    jb   L_evala_stackerr

    mov  ecx, [rdi + ASM_JIT_DESC_ARITY]
    mov  rdx, rstk
    sub  rdx, rstack_ptr
    lea  r8, [rcx * 8]
    cmp  rdx, r8
    jl   L_evala_ret

    cmp  ecx, 1
    je   1f
    mov  rdx, [rstack_ptr]                     /* pop AP(knode, c); spine args stay */
    add  rstack_ptr, 8
    mov  rn, [rdx + 8]                         /* rn = c */
    jmp  2f
1:  mov  rdx, [rstack_ptr]                     /* peek redex = AP(knode, c) */
    mov  rn, [rdx + 8]                         /* rn = c */
2:  lea  rdx, [rdi + ASM_JIT_DESC_REFS]
    movzx ecx, word ptr [rdi + ASM_JIT_DESC_AUX2] /* n_slots */
    test ecx, ecx
    jz   4f
3:  mov  r8, [rdx]
    add  rdx, 8
    sub  rstack_ptr, 8
    mov  [rstack_ptr], r8
    dec  ecx
    jnz  3b
4:  movzx ecx, word ptr [rdi + ASM_JIT_DESC_AUX3] /* n_cpush */
    test ecx, ecx
    jz   6f
5:  mov  r8, [rdx]                             /* D_INT64 node */
    add  rdx, 8
    mov  r8, [r8 + 8]                          /* raw 64-bit word */
    sub  rsp, 16
    mov  [rsp], r8                             /* matches 16B JI_CPUSH slot */
    dec  ecx
    jnz  5b
6:  jmp  qword ptr [rdi + ASM_JIT_DESC_AUX]    /* resume_pc */

L_evala_primop:
    /* evalprimop(eng=rdi, n=rsi, tag=edx, stk=rcx) -> (pr.n=rax, pr.next=edx) */
    EV_SAVE
    mov  edx, edi
    mov  rsi, rn
    mov  rdi, reng
    mov  rcx, rstk
    call SYM(evalprimop)
    EV_LOAD
    test edx, edx
    jnz  L_evala_ret                           /* PRIM_RET == 1 */
    jmp  L_evala_top                           /* PRIM_TOP == 0 */

L_evala_stackerr:
    EV_SAVE
    and  rsp, -16
    call SYM(stackerr)

L_evala_raise_div0:
    EV_SAVE
    mov  rdi, reng
    mov  esi, ASM_EXN_DIVIDEBYZERO
    and  rsp, -16
    call SYM(raise_rts)

L_evala_raise_ovf:
    EV_SAVE
    mov  rdi, reng
    mov  esi, ASM_EXN_OVERFLOW
    and  rsp, -16
    call SYM(raise_rts)

L_evala_err_constr:
    EV_SAVE
    lea  rdi, [rip + .Lstr_case_constr]
    and  rsp, -16
    call SYM(mhs_err)

.macro DEF_ARG_ERR name
L_evala_err_\name:
    EV_SAVE
    lea  rdi, [rip + .Lstr_\name]
    and  rsp, -16
    call SYM(mhs_err)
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
 *   L_alloc1_slow -> returns p0 in rdi (preserves r8..r10 for V_CASED / CONSTR2!)
 *   L_alloc2_slow -> returns p0 in rdi, p1 in rsi
 *   L_alloc3_slow -> returns p0 in rdi, p1 in rsi, p2 in rdx
 *   All update rbump_ptr / rbump_end in place; only call C gc_for() if needed.
 * ========================================================================= */

/* Internal helper: call C gc_for(eng, edi).
 * Entry rsp % 16 == 8. On return rbump_ptr = rbump_end = 0. */
L_gc_for_asm:
    sub  rsp, 8
    EV_SAVE
    mov  esi, edi
    mov  rdi, reng
    call SYM(gc_for)
    EV_LOAD
    xor  rbump_ptr, rbump_ptr
    xor  rbump_end, rbump_end
    add  rsp, 8
    ret

/* L_bump_refill_asm:
 *   Assembly-ABI version of bump_refill_body(eng) (eval.c).
 *   Updates num_free, num_alloc, next_scan_index, free_map[], rbump_ptr, rbump_end.
 *   Clobbers rax, rcx, rdx, rdi, rsi, r11 ONLY (preserves r8..r10 and all callee-saved regs!). */
L_bump_refill_asm:
    cmp  qword ptr [reng + ASM_ENG_NUM_FREE], 0
    je   .Lerr_alloc_node
    mov  rdx, [reng + ASM_ENG_NEXT_SCAN_INDEX]
    shr  rdx, 6                                /* rdx = i = next_scan_index / 64 */
    mov  rdi, [reng + ASM_ENG_FREE_MAP_NWORDS] /* rdi = nwords */
    mov  rsi, [reng + ASM_ENG_FREE_MAP]        /* rsi = fmap */
1:  cmp  rdx, rdi
    jae  .Lerr_refill_map
    mov  rax, [rsi + rdx * 8]                  /* rax = word = fmap[i] */
    test rax, rax
    jnz  2f
    inc  rdx
    jmp  1b
2:  bsf  rcx, rax                              /* rcx = k (0..63) */
    mov  rdi, rax
    shr  rdi, cl
    not  rdi                                   /* inv = ~(word >> k) */
    test rdi, rdi
    jz   3f
    bsf  r11, rdi                              /* r11 = run = CTZ(inv) */
    jmp  4f
3:  mov  r11d, 64
    sub  r11, rcx                              /* run = 64 - k */
4:  mov  rdi, rdx
    shl  rdi, 6
    add  rdi, rcx                              /* rdi = pos = i*64 + k */
    lea  rax, [rdi + r11]                      /* pos + run */
    cmp  rax, [reng + ASM_ENG_HEAP_SIZE]
    jbe  5f
    mov  r11, [reng + ASM_ENG_HEAP_SIZE]
    sub  r11, rdi                              /* clamp: run = h_size - pos */
5:  /* mask = (run == 64 ? ~0 : ((1ULL << run) - 1)) << k */
    cmp  r11, 64
    je   6f
    xchg rcx, r11                              /* cl = run, r11 = k */
    mov  eax, 1
    shl  rax, cl
    dec  rax
    xchg rcx, r11                              /* cl = k, r11 = run */
    jmp  7f
6:  mov  rax, -1
7:  shl  rax, cl
    not  rax
    and  [rsi + rdx * 8], rax                  /* fmap[i] = word & ~mask */
    /* Extend across consecutive free words if k + run == 64 and plenty of headroom */
    lea  rax, [rcx + r11]
    cmp  rax, 64
    jne  9f
    cmp  qword ptr [reng + ASM_ENG_NUM_FREE], (2 * (ASM_BUMP_MAX_WORDS + 1) * ASM_BITS_PER_WORD)
    jb   9f
    inc  rdx                                   /* j = i + 1 */
    mov  rax, [reng + ASM_ENG_HEAP_SIZE]
    shr  rax, 6                                /* full_words = h_size / 64 */
    lea  rcx, [rdx + ASM_BUMP_MAX_WORDS]       /* j_end = j + BUMP_MAX_WORDS */
    cmp  rcx, rax
    cmova rcx, rax                             /* j_end = min(j_end, full_words) */
8:  cmp  rdx, rcx
    jae  9f
    mov  rax, [rsi + rdx * 8]                  /* fmap[j] */
    cmp  rax, -1                               /* fmap[j] == ~0 ? */
    jne  81f
    mov  qword ptr [rsi + rdx * 8], 0          /* fmap[j] = 0 */
    inc  rdx
    add  r11, 64                               /* run += 64 */
    jmp  8b
81: /* Merge leading 1-bits of fmap[j] (known != ~0, so ~w2 != 0) */
    test al, 1
    jz   9f
    not  rax
    bsf  rcx, rax                              /* r2 = CTZ(~w2), 1..63 */
    mov  eax, 1
    shl  rax, cl
    dec  rax
    not  rax
    and  [rsi + rdx * 8], rax
    add  r11, rcx                              /* run += r2 */
9:  /* Update num_free, num_alloc, next_scan_index, rbump_ptr, rbump_end */
    sub  [reng + ASM_ENG_NUM_FREE], r11
    add  [reng + ASM_ENG_NUM_ALLOC], r11
    lea  rax, [rdi + r11]
    mov  [reng + ASM_ENG_NEXT_SCAN_INDEX], rax
    mov  rax, [reng + ASM_ENG_CELLS]
    shl  rdi, 4
    lea  rbump_ptr, [rax + rdi]                /* bump_ptr = &cells[pos] */
    shl  r11, 4
    lea  rbump_end, [rbump_ptr + r11]          /* bump_end = bump_ptr + run */
    ret

.Lerr_alloc_node:
    EV_SAVE
    lea  rdi, [rip + .Lstr_alloc_node]
    and  rsp, -16
    call SYM(mhs_err)

.Lerr_refill_map:
    EV_SAVE
    lea  rdi, [rip + .Lstr_refill_map]
    and  rsp, -16
    call SYM(mhs_err)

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

/* L_alloc1_slow: rbump_ptr == rbump_end. Preserves rax and r8..r10! Returns p0 in rdi. */
L_alloc1_slow:
    push rax
    push r8
    push r9
    push r10
    sub  rsp, 8                                /* entry rsp % 16 == 8; +40 -> rsp % 16 == 0 */
    cmp  qword ptr [reng + ASM_ENG_NUM_FREE], 1
    jbe  2f
    mov  rax, [reng + ASM_ENG_NUM_FREE]
    cmp  rax, [reng + ASM_ENG_GC_FREE_FLOOR]    /* -g soft GC limit, cf. ev_alloc1 */
    jae  1f
2:  mov  edi, 1
    call L_gc_for_asm
1:  call L_bump_refill_asm
    mov  rdi, rbump_ptr
    add  rbump_ptr, ASM_NODE_SIZE
    add  rsp, 8
    pop  r10
    pop  r9
    pop  r8
    pop  rax
    ret

/* L_alloc2_slow: rbump_end - rbump_ptr < 32. Returns p0 in rdi, p1 in rsi. */
L_alloc2_slow:
    sub  rsp, 8                                /* align rsp % 16 == 0 */
    mov  rax, [reng + ASM_ENG_NUM_FREE]        /* bare num_free, for -g floor check */
    mov  rcx, rbump_end
    sub  rcx, rbump_ptr
    shr  rcx, 4
    add  rcx, rax                              /* rcx = num_free + rem */
    cmp  rcx, 2
    jbe  2f
    cmp  rax, [reng + ASM_ENG_GC_FREE_FLOOR]    /* -g soft GC limit, cf. ev_alloc2 */
    jae  1f
2:  mov  edi, 2
    call L_gc_for_asm
1:  cmp  rbump_ptr, rbump_end
    jb   2f
    call L_bump_refill_asm
2:  mov  r8, rbump_ptr                         /* p0 (preserved across L_bump_refill_asm) */
    add  rbump_ptr, ASM_NODE_SIZE
    cmp  rbump_ptr, rbump_end
    jb   3f
    call L_bump_refill_asm
3:  mov  rdi, r8
    mov  rsi, rbump_ptr
    add  rbump_ptr, ASM_NODE_SIZE
    add  rsp, 8
    ret

/* L_alloc3_slow: rbump_end - rbump_ptr < 48. Returns p0 in rdi, p1 in rsi, p2 in rdx. */
L_alloc3_slow:
    sub  rsp, 8                                /* align rsp % 16 == 0 */
    mov  rax, [reng + ASM_ENG_NUM_FREE]        /* bare num_free, for -g floor check */
    mov  rcx, rbump_end
    sub  rcx, rbump_ptr
    shr  rcx, 4
    add  rcx, rax                              /* rcx = num_free + rem */
    cmp  rcx, 3
    jbe  2f
    cmp  rax, [reng + ASM_ENG_GC_FREE_FLOOR]    /* -g soft GC limit, cf. ev_alloc3 */
    jae  1f
2:  mov  edi, 3
    call L_gc_for_asm
1:  cmp  rbump_ptr, rbump_end
    jb   2f
    call L_bump_refill_asm
2:  mov  r8, rbump_ptr                         /* p0 */
    add  rbump_ptr, ASM_NODE_SIZE
    cmp  rbump_ptr, rbump_end
    jb   3f
    call L_bump_refill_asm
3:  mov  r9, rbump_ptr                         /* p1 */
    add  rbump_ptr, ASM_NODE_SIZE
    cmp  rbump_ptr, rbump_end
    jb   4f
    call L_bump_refill_asm
4:  mov  rdi, r8
    mov  rsi, r9
    mov  rdx, rbump_ptr
    add  rbump_ptr, ASM_NODE_SIZE
    add  rsp, 8
    ret

/* =========================================================================
 * Main dispatch jump table (indexed by tag - TAG_V_CONSTR, tags 18..150).
 * Kept in .text so (L_op - L_evala_jt) folds to a constant at assembly time
 * without cross-section subtractor relocations (rejected by Mach-O ld64).
 * ========================================================================= */
    .text
    .p2align 2
L_evala_jt:
    .long L_op_V_CONSTR - L_evala_jt       /* 18: V_CONSTR (compact C_0_2/C_1_2 or unwound return) */
    .long L_evala_primop - L_evala_jt      /* 19: V_TAG */
    .long L_op_V_CASED - L_evala_jt        /* 20: V_CASED */
    .long L_evala_ret - L_evala_jt         /* 21: V_LOOKD */
    .long L_op_V_CASES - L_evala_jt        /* 22: V_CASES */
    .long L_evala_ret - L_evala_jt         /* 23: V_LOOKS */
    .long L_evala_primop - L_evala_jt      /* 24: T_FIRST_REAL_TAG */
    .long L_op_T_S - L_evala_jt            /* 25: T_S */
    .long L_op_T_K - L_evala_jt            /* 26: T_K */
    .long L_op_T_I - L_evala_jt            /* 27: T_I */
    .long L_op_T_B - L_evala_jt            /* 28: T_B */
    .long L_op_T_C - L_evala_jt            /* 29: T_C */
    .long L_op_T_A - L_evala_jt            /* 30: T_A */
    .long L_op_T_Y - L_evala_jt            /* 31: T_Y */
    .long L_op_T_SS - L_evala_jt           /* 32: T_SS */
    .long L_op_T_BB - L_evala_jt           /* 33: T_BB */
    .long L_op_T_CC - L_evala_jt           /* 34: T_CC */
    .long L_op_T_P - L_evala_jt            /* 35: T_P */
    .long L_op_T_R - L_evala_jt            /* 36: T_R */
    .long L_op_T_O - L_evala_jt            /* 37: T_O */
    .long L_op_T_U - L_evala_jt            /* 38: T_U */
    .long L_op_T_Z - L_evala_jt            /* 39: T_Z */
    .long L_op_T_K2 - L_evala_jt           /* 40: T_K2 */
    .long L_op_T_K3 - L_evala_jt           /* 41: T_K3 */
    .long L_op_T_K4 - L_evala_jt           /* 42: T_K4 */
    .long L_op_T_CCB - L_evala_jt          /* 43: T_CCB */
    .long L_op_T_ADD - L_evala_jt          /* 44: T_ADD */
    .long L_op_T_SUB - L_evala_jt          /* 45: T_SUB */
    .long L_op_T_MUL - L_evala_jt          /* 46: T_MUL */
    .long L_op_T_QUOT - L_evala_jt         /* 47: T_QUOT */
    .long L_op_T_REM - L_evala_jt          /* 48: T_REM */
    .long L_op_T_SUBR - L_evala_jt         /* 49: T_SUBR */
    .long L_op_T_ADD - L_evala_jt          /* 50: T_UADD (same as T_ADD when WANT_OVERFLOW=0) */
    .long L_op_T_SUB - L_evala_jt          /* 51: T_USUB */
    .long L_op_T_MUL - L_evala_jt          /* 52: T_UMUL */
    .long L_op_T_UQUOT - L_evala_jt        /* 53: T_UQUOT */
    .long L_op_T_UREM - L_evala_jt         /* 54: T_UREM */
    .long L_op_T_SUBR - L_evala_jt         /* 55: T_USUBR */
    .long L_op_T_AND - L_evala_jt          /* 56: T_AND */
    .long L_op_T_OR - L_evala_jt           /* 57: T_OR */
    .long L_op_T_XOR - L_evala_jt          /* 58: T_XOR */
    .long L_op_T_SHL - L_evala_jt          /* 59: T_SHL */
    .long L_op_T_SHR - L_evala_jt          /* 60: T_SHR */
    .long L_op_T_ASHR - L_evala_jt         /* 61: T_ASHR */
    .long L_op_T_EQ - L_evala_jt           /* 62: T_EQ */
    .long L_op_T_NE - L_evala_jt           /* 63: T_NE */
    .long L_op_T_LT - L_evala_jt           /* 64: T_LT */
    .long L_op_T_LE - L_evala_jt           /* 65: T_LE */
    .long L_op_T_GT - L_evala_jt           /* 66: T_GT */
    .long L_op_T_GE - L_evala_jt           /* 67: T_GE */
    .long L_op_T_ULT - L_evala_jt          /* 68: T_ULT */
    .long L_op_T_ULE - L_evala_jt          /* 69: T_ULE */
    .long L_op_T_UGT - L_evala_jt          /* 70: T_UGT */
    .long L_op_T_UGE - L_evala_jt          /* 71: T_UGE */
    .long L_op_T_ICMP - L_evala_jt         /* 72: T_ICMP */
    .long L_op_T_UCMP - L_evala_jt         /* 73: T_UCMP */
    .long L_op_T_NEG - L_evala_jt          /* 74: T_NEG */
    .long L_op_T_NEG - L_evala_jt          /* 75: T_UNEG (same as T_NEG when WANT_OVERFLOW=0) */
    .long L_op_T_INV - L_evala_jt          /* 76: T_INV */
    .long L_op_T_POPCOUNT - L_evala_jt     /* 77: T_POPCOUNT */
    .long L_op_T_CLZ - L_evala_jt          /* 78: T_CLZ */
    .long L_op_T_CTZ - L_evala_jt          /* 79: T_CTZ */
    .long L_op_T_SEQ - L_evala_jt          /* 80: T_SEQ */
    .long L_op_T_C - L_evala_jt            /* 81: T_IO_BIND */
    .long L_op_T_IO_THEN - L_evala_jt      /* 82: T_IO_THEN */
    .long L_op_T_P - L_evala_jt            /* 83: T_IO_RETURN */
    .long L_op_T_BSEQ - L_evala_jt         /* 84: T_BSEQ */
    .long L_op_T_BSNE - L_evala_jt         /* 85: T_BSNE */
    .long L_op_T_BSLT - L_evala_jt         /* 86: T_BSLT */
    .long L_op_T_BSLE - L_evala_jt         /* 87: T_BSLE */
    .long L_op_T_BSGT - L_evala_jt         /* 88: T_BSGT */
    .long L_op_T_BSGE - L_evala_jt         /* 89: T_BSGE */
    .long L_op_T_BSCMP - L_evala_jt        /* 90: T_BSCMP */
    .long L_op_T_ADD64 - L_evala_jt         /* 91: T_ADD64 */
    .long L_op_T_SUB64 - L_evala_jt         /* 92: T_SUB64 */
    .long L_op_T_MUL64 - L_evala_jt         /* 93: T_MUL64 */
    .long L_op_T_QUOT64 - L_evala_jt        /* 94: T_QUOT64 */
    .long L_op_T_REM64 - L_evala_jt         /* 95: T_REM64 */
    .long L_op_T_SUBR64 - L_evala_jt        /* 96: T_SUBR64 */
    .long L_op_T_NEG64 - L_evala_jt         /* 97: T_NEG64 */
    .long L_op_T_ADD64 - L_evala_jt         /* 98: T_UADD64 */
    .long L_op_T_SUB64 - L_evala_jt         /* 99: T_USUB64 */
    .long L_op_T_MUL64 - L_evala_jt         /* 100: T_UMUL64 */
    .long L_op_T_UQUOT64 - L_evala_jt       /* 101: T_UQUOT64 */
    .long L_op_T_UREM64 - L_evala_jt        /* 102: T_UREM64 */
    .long L_op_T_SUBR64 - L_evala_jt        /* 103: T_USUBR64 */
    .long L_op_T_NEG64 - L_evala_jt         /* 104: T_UNEG64 */
    .long L_op_T_AND64 - L_evala_jt         /* 105: T_AND64 */
    .long L_op_T_OR64 - L_evala_jt          /* 106: T_OR64 */
    .long L_op_T_XOR64 - L_evala_jt         /* 107: T_XOR64 */
    .long L_op_T_INV64 - L_evala_jt         /* 108: T_INV64 */
    .long L_op_T_SHL64 - L_evala_jt         /* 109: T_SHL64 */
    .long L_op_T_SHR64 - L_evala_jt         /* 110: T_SHR64 */
    .long L_op_T_ASHR64 - L_evala_jt        /* 111: T_ASHR64 */
    .long L_op_T_POPCOUNT64 - L_evala_jt    /* 112: T_POPCOUNT64 */
    .long L_op_T_CLZ64 - L_evala_jt         /* 113: T_CLZ64 */
    .long L_op_T_CTZ64 - L_evala_jt         /* 114: T_CTZ64 */
    .long L_op_T_EQ64 - L_evala_jt          /* 115: T_EQ64 */
    .long L_op_T_NE64 - L_evala_jt          /* 116: T_NE64 */
    .long L_op_T_LT64 - L_evala_jt          /* 117: T_LT64 */
    .long L_op_T_LE64 - L_evala_jt          /* 118: T_LE64 */
    .long L_op_T_GT64 - L_evala_jt          /* 119: T_GT64 */
    .long L_op_T_GE64 - L_evala_jt          /* 120: T_GE64 */
    .long L_op_T_ULT64 - L_evala_jt         /* 121: T_ULT64 */
    .long L_op_T_ULE64 - L_evala_jt         /* 122: T_ULE64 */
    .long L_op_T_UGT64 - L_evala_jt         /* 123: T_UGT64 */
    .long L_op_T_UGE64 - L_evala_jt         /* 124: T_UGE64 */
    .long L_op_T_ICMP64 - L_evala_jt        /* 125: T_ICMP64 */
    .long L_op_T_UCMP64 - L_evala_jt        /* 126: T_UCMP64 */
    .long L_op_T_FADD - L_evala_jt          /* 127: T_FADD */
    .long L_op_T_FSUB - L_evala_jt          /* 128: T_FSUB */
    .long L_op_T_FMUL - L_evala_jt          /* 129: T_FMUL */
    .long L_op_T_FDIV - L_evala_jt          /* 130: T_FDIV */
    .long L_op_T_FNEG - L_evala_jt          /* 131: T_FNEG */
    .long L_op_T_FEQ - L_evala_jt           /* 132: T_FEQ */
    .long L_op_T_FNE - L_evala_jt           /* 133: T_FNE */
    .long L_op_T_FLT - L_evala_jt           /* 134: T_FLT */
    .long L_op_T_FLE - L_evala_jt           /* 135: T_FLE */
    .long L_op_T_FGT - L_evala_jt           /* 136: T_FGT */
    .long L_op_T_FGE - L_evala_jt           /* 137: T_FGE */
    .long L_op_T_DADD - L_evala_jt          /* 138: T_DADD */
    .long L_op_T_DSUB - L_evala_jt          /* 139: T_DSUB */
    .long L_op_T_DMUL - L_evala_jt          /* 140: T_DMUL */
    .long L_op_T_DDIV - L_evala_jt          /* 141: T_DDIV */
    .long L_op_T_DNEG - L_evala_jt          /* 142: T_DNEG */
    .long L_op_T_DEQ - L_evala_jt           /* 143: T_DEQ */
    .long L_op_T_DNE - L_evala_jt           /* 144: T_DNE */
    .long L_op_T_DLT - L_evala_jt           /* 145: T_DLT */
    .long L_op_T_DLE - L_evala_jt           /* 146: T_DLE */
    .long L_op_T_DGT - L_evala_jt           /* 147: T_DGT */
    .long L_op_T_DGE - L_evala_jt           /* 148: T_DGE */
    .long L_op_T_BSAPPEND - L_evala_jt      /* 149: T_BSAPPEND */
    .long L_op_T_BSAPPENDDOT - L_evala_jt   /* 150: T_BSAPPENDDOT */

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

#if !defined(__APPLE__)
    .section .note.GNU-stack,"",@progbits
#endif

#endif /* HAS_ASM && __x86_64__ && !_WIN32 */
