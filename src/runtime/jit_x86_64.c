/* Copyright 2026 Lennart Augustsson
 * See LICENSE file for full license.
 */
/*
 * The x86-64 (System V ABI) backend of the JIT: it turns the instructions of
 * jit.c into x86-64 machine code, and into text for the listing (+RTS -dj).
 * This file is included by jit.c, which defines struct jc_insn.
 *
 * Register mapping (matches src/runtime/eval_x86_64.S):
 *   rax (0)  = JR_R0   (rn)
 *   rdi (7)  = JR_R1   (entry jit_desc *, ALLOC1 result)
 *   rsi (6)  = JR_R2   (runtime helper target for jc_x_call / jc_x_jump)
 *   r8..r11  = JR_T0..JR_T3 (temporaries)
 *   r12 (12) = JR_BASE (rstk)
 *   rbx (3)  = JR_STK  (rstack_ptr)
 *   r13 (13) = JR_LIMIT (rstack_limit)
 *   r14 (14) = JR_BUMP (rbump_ptr)
 *   r15 (15) = JR_BEND (rbump_end)
 *   rbp (5)  = reng    (struct engine *eng)
 *   rcx (1), rdx (2) = unpinned backend scratch registers
 *   JR_SLICE = memory [rbp + ASM_ENG_GLOB_SLICE]
 *   JR_DINT  = immediate DATA_TAG_INT
 *   JR_DIND  = immediate DATA_TAG_IND
 *   JR_LR    = C-stack return address (handled by call/ret)
 *
 * Baseline x86-64 + SSE2 only (no AVX/BMI/POPCNT required).
 * Uses a simple 2-pass byte assembler with always-rel32 branches and no
 * literal pool.
 */

enum {
  XA_RAX = 0, XA_RCX = 1, XA_RDX = 2, XA_RBX = 3,
  XA_RSP = 4, XA_RBP = 5, XA_RSI = 6, XA_RDI = 7,
  XA_R8  = 8, XA_R9  = 9, XA_R10 = 10, XA_R11 = 11,
  XA_R12 = 12, XA_R13 = 13, XA_R14 = 14, XA_R15 = 15,
  XA_NONE = 255
};

static const uint8_t ja_reg[JR_NUM] = {
  [JR_R0] = XA_RAX, [JR_R1] = XA_RDI, [JR_R2] = XA_RSI,
  [JR_T0] = XA_R8,  [JR_T1] = XA_R9,  [JR_T2] = XA_R10, [JR_T3] = XA_R11,
  [JR_BASE] = XA_R12, [JR_STK] = XA_RBX, [JR_LIMIT] = XA_R13,
  [JR_SLICE] = XA_NONE,
  [JR_BUMP] = XA_R14, [JR_BEND] = XA_R15,
  [JR_DINT] = XA_NONE, [JR_DIND] = XA_NONE,
  [JR_LR] = XA_NONE,
};

static const char *const xa_r64[16] = {
  "rax", "rcx", "rdx", "rbx", "rsp", "rbp", "rsi", "rdi",
  "r8",  "r9",  "r10", "r11", "r12", "r13", "r14", "r15"
};
static const char *const xa_r32[16] = {
  "eax", "ecx", "edx", "ebx", "esp", "ebp", "esi", "edi",
  "r8d", "r9d", "r10d","r11d","r12d","r13d","r14d","r15d"
};
static const char *const xa_r8[16] = {
  "al",  "cl",  "dl",  "bl",  "spl", "bpl", "sil", "dil",
  "r8b", "r9b", "r10b","r11b","r12b","r13b","r14b","r15b"
};

/* Condition codes (0x80 + code is the 2-byte jcc opcode 0F 8x).
 * For FP conditions after ucomisd/ucomiss (NaN sets ZF=PF=CF=1):
 *   JC_FGT (ja) and JC_FGE (jae) are naturally false on NaN.
 *   JC_FEQ, JC_FLT, JC_FLE emit `jp +6; jcc rel32` so NaN is false.
 *   JC_FNE emits `jp rel32; jne rel32` so NaN is true. */
static const struct { uint8_t code; const char *name; } ja_cond[JC_NUMCOND] = {
  [JC_EQ]  = { 0x4, "e"  }, [JC_NE]  = { 0x5, "ne" },
  [JC_HS]  = { 0x3, "ae" }, [JC_LO]  = { 0x2, "b"  },
  [JC_HI]  = { 0x7, "a"  }, [JC_LS]  = { 0x6, "be" },
  [JC_GE]  = { 0xd, "ge" }, [JC_LT]  = { 0xc, "l"  },
  [JC_GT]  = { 0xf, "g"  }, [JC_LE]  = { 0xe, "le" },
  [JC_FEQ] = { 0x4, "fe" }, [JC_FNE] = { 0x5, "fne"},
  [JC_FLT] = { 0x2, "fb" }, [JC_FLE] = { 0x6, "fbe"},
  [JC_FGT] = { 0x7, "fa" }, [JC_FGE] = { 0x3, "fae"},
};

#define JA_TXT      96          /* max text length of one machine instruction */
#define JA_MAXLINES 24          /* max machine instructions per jc_insn */
#define JA_MAXBYTES 112         /* max bytes per jc_insn */

static const char *
ja_regname(int r)
{
  if (r == JR_SLICE) return "[rbp+slice]";
  if (r == JR_DINT)  return "D_INT";
  if (r == JR_DIND)  return "D_IND";
  if (r == JR_LR)    return "lr";
  return xa_r64[ja_reg[r]];
}

/* The state of the assembly of a function, which the listing and site table use. */
static int      *ja_offs;       /* byte offset of each jc_insn */
static int      *ja_labels;     /* byte offset of each label */
static uintptr_t ja_base;       /* destination runtime address of assembled code */

/* Listing buffer for one jc_insn. */
struct xa_line {
  int  off;                     /* byte offset within the jc_insn */
  int  len;                     /* byte length of this machine insn */
  char txt[JA_TXT];
};

struct xa_buf {
  uint8_t        *out;          /* output buffer (NULL in pass 1 size measurement) */
  int             pc;           /* base byte offset of this jc_insn */
  int             len;          /* bytes emitted so far for this jc_insn */
  bool            pass2;        /* true when label offsets are valid */
  struct xa_line *lines;        /* optional listing lines (NULL when not listing) */
  int             nlines;
  int             line_start;
};

static inline void
xa_b(struct xa_buf *b, uint8_t v)
{
  if (b->out)
    b->out[b->len] = v;
  b->len++;
}

static inline void
xa_u32(struct xa_buf *b, uint32_t v)
{
  xa_b(b, (uint8_t)v);
  xa_b(b, (uint8_t)(v >> 8));
  xa_b(b, (uint8_t)(v >> 16));
  xa_b(b, (uint8_t)(v >> 24));
}

static inline void
xa_u64(struct xa_buf *b, uint64_t v)
{
  xa_u32(b, (uint32_t)v);
  xa_u32(b, (uint32_t)(v >> 32));
}

static inline void
xa_rex(struct xa_buf *b, bool w, int reg, int idx, int rm)
{
  uint8_t v = 0x40 | (w ? 8 : 0) | ((reg & 8) ? 4 : 0) | ((idx & 8) ? 2 : 0) | ((rm & 8) ? 1 : 0);
  if (v != 0x40)
    xa_b(b, v);
}

static inline void
xa_rex_force(struct xa_buf *b, bool w, int reg, int idx, int rm)
{
  uint8_t v = 0x40 | (w ? 8 : 0) | ((reg & 8) ? 4 : 0) | ((idx & 8) ? 2 : 0) | ((rm & 8) ? 1 : 0);
  xa_b(b, v);
}

static inline void
xa_modrm_reg(struct xa_buf *b, int reg, int rm)
{
  xa_b(b, (uint8_t)(0xC0 | ((reg & 7) << 3) | (rm & 7)));
}

/* Emit ModRM (+ optional SIB + optional disp8/disp32) for [base + disp]. */
static void
xa_modrm_mem(struct xa_buf *b, int reg, int base, int disp)
{
  int b7 = base & 7;
  int r7 = reg & 7;
  uint8_t mod;
  if (disp == 0 && b7 != 5)
    mod = 0x00;
  else if (disp >= -128 && disp <= 127)
    mod = 0x40;
  else
    mod = 0x80;
  xa_b(b, (uint8_t)(mod | (r7 << 3) | b7));
  if (b7 == 4)                  /* rsp / r12 require SIB */
    xa_b(b, 0x24);
  if (mod == 0x40)
    xa_b(b, (uint8_t)(int8_t)disp);
  else if (mod == 0x80)
    xa_u32(b, (uint32_t)disp);
}

/* Emit ModRM + SIB for [base + idx * scale] (disp == 0, base != rbp/r13). */
static void
xa_modrm_sib(struct xa_buf *b, int reg, int base, int idx, int scale_log2)
{
  xa_b(b, (uint8_t)(((reg & 7) << 3) | 4));
  xa_b(b, (uint8_t)((scale_log2 << 6) | ((idx & 7) << 3) | (base & 7)));
}

static void
xa_begin(struct xa_buf *b)
{
  b->line_start = b->len;
}

static void
xa_end(struct xa_buf *b, const char *fmt, ...)
{
  if (!b->lines)
    return;
  if (b->nlines >= JA_MAXLINES)
    jc_fail("too many listing lines");
  struct xa_line *l = &b->lines[b->nlines++];
  l->off = b->line_start;
  l->len = b->len - b->line_start;
  va_list ap;
  va_start(ap, fmt);
  vsnprintf(l->txt, JA_TXT, fmt, ap);
  va_end(ap);
}

/* Format [base + disp] for listing. */
static const char *
xa_mem_str(int base, int disp)
{
  static char buf[4][32];
  static int k;
  char *s = buf[k++ & 3];
  if (disp == 0)
    snprintf(s, sizeof buf[0], "[%s]", xa_r64[base]);
  else if (disp > 0)
    snprintf(s, sizeof buf[0], "[%s + %d]", xa_r64[base], disp);
  else
    snprintf(s, sizeof buf[0], "[%s - %d]", xa_r64[base], -disp);
  return s;
}

/* Low-level instruction emitters (each records one listing line). */

static void
xa_mov64(struct xa_buf *b, int dst, int src)
{
  if (dst == src)
    return;
  xa_begin(b);
  xa_rex(b, true, src, 0, dst);
  xa_b(b, 0x89);
  xa_modrm_reg(b, src, dst);
  xa_end(b, "mov %s, %s", xa_r64[dst], xa_r64[src]);
}

static void
xa_mov32(struct xa_buf *b, int dst, int src)
{
  xa_begin(b);
  xa_rex(b, false, src, 0, dst);
  xa_b(b, 0x89);
  xa_modrm_reg(b, src, dst);
  xa_end(b, "mov %s, %s", xa_r32[dst], xa_r32[src]);
}

static void
xa_xor32_self(struct xa_buf *b, int r)
{
  xa_begin(b);
  xa_rex(b, false, r, 0, r);
  xa_b(b, 0x31);
  xa_modrm_reg(b, r, r);
  xa_end(b, "xor %s, %s", xa_r32[r], xa_r32[r]);
}

static void
xa_alu64_rr(struct xa_buf *b, uint8_t opc, const char *name, int dst, int src)
{
  xa_begin(b);
  xa_rex(b, true, src, 0, dst);
  xa_b(b, opc);
  xa_modrm_reg(b, src, dst);
  xa_end(b, "%s %s, %s", name, xa_r64[dst], xa_r64[src]);
}

static void
xa_imul64_rr(struct xa_buf *b, int dst, int src)
{
  xa_begin(b);
  xa_rex(b, true, dst, 0, src);
  xa_b(b, 0x0F);
  xa_b(b, 0xAF);
  xa_modrm_reg(b, dst, src);
  xa_end(b, "imul %s, %s", xa_r64[dst], xa_r64[src]);
}

static void
xa_alu64_ri(struct xa_buf *b, int subop, const char *name, int dst, int32_t imm)
{
  xa_begin(b);
  xa_rex(b, true, 0, 0, dst);
  if (imm >= -128 && imm <= 127) {
    xa_b(b, 0x83);
    xa_modrm_reg(b, subop, dst);
    xa_b(b, (uint8_t)(int8_t)imm);
  } else {
    xa_b(b, 0x81);
    xa_modrm_reg(b, subop, dst);
    xa_u32(b, (uint32_t)imm);
  }
  xa_end(b, "%s %s, %d", name, xa_r64[dst], (int)imm);
}

static void
xa_alu32_ri(struct xa_buf *b, int subop, const char *name, int dst, int32_t imm)
{
  xa_begin(b);
  xa_rex(b, false, 0, 0, dst);
  if (imm >= -128 && imm <= 127) {
    xa_b(b, 0x83);
    xa_modrm_reg(b, subop, dst);
    xa_b(b, (uint8_t)(int8_t)imm);
  } else {
    xa_b(b, 0x81);
    xa_modrm_reg(b, subop, dst);
    xa_u32(b, (uint32_t)imm);
  }
  if (subop == 4)
    xa_end(b, "%s %s, 0x%x", name, xa_r32[dst], (unsigned)imm);
  else
    xa_end(b, "%s %s, %d", name, xa_r32[dst], (int)imm);
}

static void
xa_shift_imm(struct xa_buf *b, bool w, int subop, const char *name, int dst, int sh)
{
  xa_begin(b);
  xa_rex(b, w, 0, 0, dst);
  if (sh == 1) {
    xa_b(b, 0xD1);
    xa_modrm_reg(b, subop, dst);
  } else {
    xa_b(b, 0xC1);
    xa_modrm_reg(b, subop, dst);
    xa_b(b, (uint8_t)sh);
  }
  xa_end(b, "%s %s, %d", name, w ? xa_r64[dst] : xa_r32[dst], sh);
}

static void
xa_shift_cl(struct xa_buf *b, int subop, const char *name, int dst)
{
  xa_begin(b);
  xa_rex(b, true, 0, 0, dst);
  xa_b(b, 0xD3);
  xa_modrm_reg(b, subop, dst);
  xa_end(b, "%s %s, cl", name, xa_r64[dst]);
}

static void
xa_load64(struct xa_buf *b, int dst, int base, int disp)
{
  xa_begin(b);
  xa_rex(b, true, dst, 0, base);
  xa_b(b, 0x8B);
  xa_modrm_mem(b, dst, base, disp);
  xa_end(b, "mov %s, %s", xa_r64[dst], xa_mem_str(base, disp));
}

static void
xa_store64(struct xa_buf *b, int base, int disp, int src)
{
  xa_begin(b);
  xa_rex(b, true, src, 0, base);
  xa_b(b, 0x89);
  xa_modrm_mem(b, src, base, disp);
  xa_end(b, "mov %s, %s", xa_mem_str(base, disp), xa_r64[src]);
}

static void
xa_store64_imm(struct xa_buf *b, int base, int disp, int32_t imm, const char *cmt)
{
  xa_begin(b);
  xa_rex(b, true, 0, 0, base);
  xa_b(b, 0xC7);
  xa_modrm_mem(b, 0, base, disp);
  xa_u32(b, (uint32_t)imm);
  xa_end(b, "mov qword ptr %s, 0x%x%s%s", xa_mem_str(base, disp), (unsigned)imm,
         cmt && cmt[0] ? " ; " : "", cmt ? cmt : "");
}

static void
xa_lea(struct xa_buf *b, int dst, int base, int disp)
{
  xa_begin(b);
  xa_rex(b, true, dst, 0, base);
  xa_b(b, 0x8D);
  xa_modrm_mem(b, dst, base, disp);
  xa_end(b, "lea %s, %s", xa_r64[dst], xa_mem_str(base, disp));
}

static void
xa_jcc_rel32(struct xa_buf *b, uint8_t cc, const char *ccname, int lbl)
{
  xa_begin(b);
  xa_b(b, 0x0F);
  xa_b(b, (uint8_t)(0x80 | cc));
  int32_t rel = b->pass2 ? (int32_t)(ja_labels[lbl] - (b->pc + b->len + 4)) : 0;
  xa_u32(b, (uint32_t)rel);
  xa_end(b, "j%s L%d", ccname, lbl);
}

static void
xa_jcc_short(struct xa_buf *b, uint8_t cc, const char *ccname, int8_t rel)
{
  xa_begin(b);
  xa_b(b, (uint8_t)(0x70 | cc));
  xa_b(b, (uint8_t)rel);
  xa_end(b, "j%s +%d", ccname, (int)rel);
}

static void
xa_jmp_short(struct xa_buf *b, int8_t rel)
{
  xa_begin(b);
  xa_b(b, 0xEB);
  xa_b(b, (uint8_t)rel);
  xa_end(b, "jmp +%d", (int)rel);
}

static void
xa_patch_short(struct xa_buf *b, int jend, int line_idx, const char *mnem)
{
  int rel = b->len - jend;
  if (rel < -128 || rel > 127)
    jc_fail("short branch out of range");
  if (b->out)
    b->out[jend - 1] = (uint8_t)(int8_t)rel;
  if (b->lines && line_idx < b->nlines)
    snprintf(b->lines[line_idx].txt, JA_TXT, "%s +%d", mnem, rel);
}

static void
xa_sse_rr(struct xa_buf *b, uint8_t pfx, uint8_t opc, const char *name, int dst, int src)
{
  xa_begin(b);
  if (pfx)
    xa_b(b, pfx);
  xa_rex(b, false, dst, 0, src);
  xa_b(b, 0x0F);
  xa_b(b, opc);
  xa_modrm_reg(b, dst, src);
  xa_end(b, "%s xmm%d, xmm%d", name, dst, src);
}

static void
xa_mov_to_xmm(struct xa_buf *b, bool flt, int xd, int gs)
{
  xa_begin(b);
  xa_b(b, 0x66);
  xa_rex(b, !flt, xd, 0, gs);
  xa_b(b, 0x0F);
  xa_b(b, 0x6E);
  xa_modrm_reg(b, xd, gs);
  xa_end(b, "%s xmm%d, %s", flt ? "movd" : "movq", xd, flt ? xa_r32[gs] : xa_r64[gs]);
}

static void
xa_mov_from_xmm(struct xa_buf *b, bool flt, int gd, int xs)
{
  xa_begin(b);
  xa_b(b, 0x66);
  xa_rex(b, !flt, xs, 0, gd);
  xa_b(b, 0x0F);
  xa_b(b, 0x7E);
  xa_modrm_reg(b, xs, gd);
  xa_end(b, "%s %s, xmm%d", flt ? "movd" : "movq", flt ? xa_r32[gd] : xa_r64[gd], xs);
}

static void
xa_cvtsi2fp(struct xa_buf *b, bool flt, int xd, int gs)
{
  xa_begin(b);
  xa_b(b, flt ? 0xF3 : 0xF2);
  xa_rex(b, true, xd, 0, gs);
  xa_b(b, 0x0F);
  xa_b(b, 0x2A);
  xa_modrm_reg(b, xd, gs);
  xa_end(b, "%s xmm%d, %s", flt ? "cvtsi2ss" : "cvtsi2sd", xd, xa_r64[gs]);
}

/* Encode one abstract jc_insn into b. */
static void
xa_emit(struct xa_buf *b, const struct jc_insn *i)
{
  int a = ja_reg[i->a], rb = ja_reg[i->b], c = ja_reg[i->c];
  bool flt = i->ty == JT_FLT;
  int stk = XA_RBX;

  switch (i->op) {
  case JI_LABEL:
    return;

  case JI_LI: {
    uint64_t w = i->imm64;
    const char *sep = i->cmt[0] ? " ; " : "";
    if (w == 0) {
      xa_begin(b);
      xa_rex(b, false, a, 0, a);
      xa_b(b, 0x31);
      xa_modrm_reg(b, a, a);
      xa_end(b, "xor %s, %s%s%s", xa_r32[a], xa_r32[a], sep, i->cmt);
    } else if (w <= 0xFFFFFFFFULL) {
      xa_begin(b);
      xa_rex(b, false, 0, 0, a);
      xa_b(b, (uint8_t)(0xB8 | (a & 7)));
      xa_u32(b, (uint32_t)w);
      xa_end(b, "mov %s, 0x%"PRIx64"%s%s", xa_r32[a], w, sep, i->cmt);
    } else if ((int64_t)w >= INT32_MIN && (int64_t)w <= INT32_MAX) {
      xa_begin(b);
      xa_rex(b, true, 0, 0, a);
      xa_b(b, 0xC7);
      xa_modrm_reg(b, 0, a);
      xa_u32(b, (uint32_t)w);
      xa_end(b, "mov %s, %"PRId64"%s%s", xa_r64[a], (int64_t)w, sep, i->cmt);
    } else {
      xa_begin(b);
      xa_rex(b, true, 0, 0, a);
      xa_b(b, (uint8_t)(0xB8 | (a & 7)));
      xa_u64(b, w);
      xa_end(b, "movabs %s, 0x%"PRIx64"%s%s", xa_r64[a], w, sep, i->cmt);
    }
    return;
  }

  case JI_B: {
    xa_begin(b);
    xa_b(b, 0xE9);
    int32_t rel = b->pass2 ? (int32_t)(ja_labels[i->imm] - (b->pc + b->len + 4)) : 0;
    xa_u32(b, (uint32_t)rel);
    xa_end(b, "jmp L%d", i->imm);
    return;
  }

  case JI_BCOND: {
    int cc = i->a;
    if (cc == JC_FEQ || cc == JC_FLT || cc == JC_FLE) {
      xa_jcc_short(b, 0xA, "p", 6);      /* NaN (PF=1) -> skip the 6-byte jcc rel32 */
      const char *mn = cc == JC_FEQ ? "e" : cc == JC_FLT ? "b" : "be";
      xa_jcc_rel32(b, ja_cond[cc].code, mn, i->imm);
    } else if (cc == JC_FNE) {
      xa_jcc_rel32(b, 0xA, "p", i->imm); /* NaN -> branch */
      xa_jcc_rel32(b, 0x5, "ne", i->imm);
    } else if (cc == JC_FGT || cc == JC_FGE) {
      xa_jcc_rel32(b, ja_cond[cc].code, cc == JC_FGT ? "a" : "ae", i->imm);
    } else {
      xa_jcc_rel32(b, ja_cond[cc].code, ja_cond[cc].name, i->imm);
    }
    return;
  }

  case JI_TBZW:
  case JI_TBNZW: {
    int bit = i->imm2;
    if (bit < 0 || bit >= 32)
      jc_fail("tbz bit out of range");
    xa_begin(b);
    if (bit < 8) {
      if (a >= 4)
        xa_rex_force(b, false, 0, 0, a);
      xa_b(b, 0xF6);
      xa_modrm_reg(b, 0, a);
      xa_b(b, (uint8_t)(1u << bit));
      xa_end(b, "test %s, 0x%x", xa_r8[a], 1u << bit);
    } else {
      xa_rex(b, false, 0, 0, a);
      xa_b(b, 0xF7);
      xa_modrm_reg(b, 0, a);
      xa_u32(b, 1u << bit);
      xa_end(b, "test %s, 0x%x", xa_r32[a], 1u << bit);
    }
    if (i->op == JI_TBZW)
      xa_jcc_rel32(b, 0x4, "z", i->imm);
    else
      xa_jcc_rel32(b, 0x5, "nz", i->imm);
    return;
  }

  case JI_BR:
    xa_begin(b);
    xa_rex(b, false, 0, 0, a);
    xa_b(b, 0xFF);
    xa_modrm_reg(b, 4, a);
    xa_end(b, "jmp %s", xa_r64[a]);
    return;

  case JI_BLR:
    xa_begin(b);
    xa_rex(b, false, 0, 0, a);
    xa_b(b, 0xFF);
    xa_modrm_reg(b, 2, a);
    xa_end(b, "call %s", xa_r64[a]);
    return;

  case JI_JMP_ABS:
  case JI_CALL_ABS:
  case JI_CCALL_CALL: {
    bool is_call = (i->op == JI_CALL_ABS || i->op == JI_CCALL_CALL);
    int tmpreg = (i->op == JI_CCALL_CALL) ? XA_R11 : XA_RSI;
    const char *mn = is_call ? "call" : "jmp";
    const char *sep = i->cmt[0] ? " ; " : "";
    int64_t rel = ja_base ? ((int64_t)(uintptr_t)i->imm64 - (int64_t)(ja_base + (uintptr_t)b->pc + 5)) : INT64_MAX;
    if (ja_base && rel >= INT32_MIN && rel <= INT32_MAX) {
      xa_begin(b);
      xa_b(b, is_call ? 0xE8 : 0xE9);
      xa_u32(b, (uint32_t)(int32_t)rel);
      xa_end(b, "%s 0x%"PRIx64"%s%s", mn, i->imm64, sep, i->cmt);
    } else {
      /* Fallback when target is outside +/-2 GB: use r11 for C calls so GPR
       * arg rsi is preserved, or rsi for runtime helper calls/jumps. */
      xa_begin(b);
      xa_rex(b, true, 0, 0, tmpreg);
      xa_b(b, (uint8_t)(0xB8 | (tmpreg & 7)));
      xa_u64(b, i->imm64);
      xa_end(b, "movabs %s, 0x%"PRIx64"%s%s", xa_r64[tmpreg], i->imm64, sep, i->cmt);
      xa_begin(b);
      xa_rex(b, false, 0, 0, tmpreg);
      xa_b(b, 0xFF);
      xa_modrm_reg(b, is_call ? 2 : 4, tmpreg);
      xa_end(b, "%s %s", mn, xa_r64[tmpreg]);
    }
    return;
  }

  case JI_RET:
    xa_begin(b);
    xa_b(b, 0xC3);
    xa_end(b, "ret");
    return;

  case JI_MOV:
    xa_mov64(b, a, rb);
    return;

  case JI_MOVW:
    xa_mov32(b, a, rb);
    return;

  case JI_ADD:
  case JI_AND:
  case JI_OR:
  case JI_XOR: {
    uint8_t opc = i->op == JI_ADD ? 0x01 : i->op == JI_AND ? 0x21 : i->op == JI_OR ? 0x09 : 0x31;
    const char *nm = i->op == JI_ADD ? "add" : i->op == JI_AND ? "and" : i->op == JI_OR ? "or" : "xor";
    if (a == rb) {
      xa_alu64_rr(b, opc, nm, a, c);
    } else if (a == c) {
      xa_alu64_rr(b, opc, nm, a, rb);
    } else {
      xa_mov64(b, a, rb);
      xa_alu64_rr(b, opc, nm, a, c);
    }
    return;
  }

  case JI_SUB:
    if (a == rb) {
      xa_alu64_rr(b, 0x29, "sub", a, c);
    } else if (a == c) {
      xa_mov64(b, XA_RCX, rb);
      xa_alu64_rr(b, 0x29, "sub", XA_RCX, c);
      xa_mov64(b, a, XA_RCX);
    } else {
      xa_mov64(b, a, rb);
      xa_alu64_rr(b, 0x29, "sub", a, c);
    }
    return;

  case JI_MUL:
    if (a == rb) {
      xa_imul64_rr(b, a, c);
    } else if (a == c) {
      xa_imul64_rr(b, a, rb);
    } else {
      xa_mov64(b, a, rb);
      xa_imul64_rr(b, a, c);
    }
    return;

  case JI_SHL:
  case JI_SHR:
  case JI_SAR: {
    int subop = i->op == JI_SHL ? 4 : i->op == JI_SHR ? 5 : 7;
    const char *nm = i->op == JI_SHL ? "shl" : i->op == JI_SHR ? "shr" : "sar";
    xa_mov64(b, XA_RCX, c);
    xa_mov64(b, a, rb);
    xa_shift_cl(b, subop, nm, a);
    return;
  }

  case JI_SDIV:
    xa_mov64(b, XA_RCX, c);
    xa_mov64(b, XA_RAX, rb);
    xa_begin(b); xa_b(b, 0x48); xa_b(b, 0x99); xa_end(b, "cqo");
    xa_begin(b); xa_b(b, 0x48); xa_b(b, 0xF7); xa_modrm_reg(b, 7, XA_RCX); xa_end(b, "idiv rcx");
    xa_mov64(b, a, XA_RAX);
    return;

  case JI_SREM: {
    /* Guard rhs == -1 -> 0 so INT64_MIN % -1 never traps with SIGFPE. */
    xa_mov64(b, XA_RCX, c);
    xa_xor32_self(b, XA_RDX);
    xa_alu64_ri(b, 7, "cmp", XA_RCX, -1);
    int8_t skip = (int8_t)((rb != XA_RAX ? 3 : 0) + 2 + 3);
    xa_jcc_short(b, 0x4, "e", skip);
    xa_mov64(b, XA_RAX, rb);
    xa_begin(b); xa_b(b, 0x48); xa_b(b, 0x99); xa_end(b, "cqo");
    xa_begin(b); xa_b(b, 0x48); xa_b(b, 0xF7); xa_modrm_reg(b, 7, XA_RCX); xa_end(b, "idiv rcx");
    xa_mov64(b, a, XA_RDX);
    return;
  }

  case JI_UDIV:
  case JI_UREM:
    xa_mov64(b, XA_RCX, c);
    xa_mov64(b, XA_RAX, rb);
    xa_xor32_self(b, XA_RDX);
    xa_begin(b); xa_b(b, 0x48); xa_b(b, 0xF7); xa_modrm_reg(b, 6, XA_RCX); xa_end(b, "div rcx");
    xa_mov64(b, a, i->op == JI_UDIV ? XA_RAX : XA_RDX);
    return;

  case JI_NEG:
  case JI_NOT:
    xa_mov64(b, a, rb);
    xa_begin(b);
    xa_rex(b, true, 0, 0, a);
    xa_b(b, 0xF7);
    xa_modrm_reg(b, i->op == JI_NEG ? 3 : 2, a);
    xa_end(b, "%s %s", i->op == JI_NEG ? "neg" : "not", xa_r64[a]);
    return;

  case JI_CLZ:
    /* bsr sets ZF=1 iff rb==0; 127^63 == 64, and k^63 == 63-k for k in 0..63. */
    xa_begin(b);
    xa_b(b, 0xBA);
    xa_u32(b, 127);
    xa_end(b, "mov edx, 127");
    xa_begin(b);
    xa_rex(b, true, a, 0, rb);
    xa_b(b, 0x0F);
    xa_b(b, 0xBD);
    xa_modrm_reg(b, a, rb);
    xa_end(b, "bsr %s, %s", xa_r64[a], xa_r64[rb]);
    xa_begin(b);
    xa_rex(b, true, a, 0, XA_RDX);
    xa_b(b, 0x0F);
    xa_b(b, 0x44);
    xa_modrm_reg(b, a, XA_RDX);
    xa_end(b, "cmove %s, rdx", xa_r64[a]);
    xa_alu64_ri(b, 6, "xor", a, 63);
    return;

  case JI_CTZ:
    xa_begin(b);
    xa_b(b, 0xBA);
    xa_u32(b, 64);
    xa_end(b, "mov edx, 64");
    xa_begin(b);
    xa_rex(b, true, a, 0, rb);
    xa_b(b, 0x0F);
    xa_b(b, 0xBC);
    xa_modrm_reg(b, a, rb);
    xa_end(b, "bsf %s, %s", xa_r64[a], xa_r64[rb]);
    xa_begin(b);
    xa_rex(b, true, a, 0, XA_RDX);
    xa_b(b, 0x0F);
    xa_b(b, 0x44);
    xa_modrm_reg(b, a, XA_RDX);
    xa_end(b, "cmove %s, rdx", xa_r64[a]);
    return;

  case JI_POPCNT:
#if defined(__POPCNT__)
    xa_begin(b);
    xa_b(b, 0xF3);
    xa_rex(b, true, a, 0, rb);
    xa_b(b, 0x0F);
    xa_b(b, 0xB8);
    xa_modrm_reg(b, a, rb);
    xa_end(b, "popcnt %s, %s", xa_r64[a], xa_r64[rb]);
#else
    xa_mov64(b, a, rb);
    xa_mov64(b, XA_RDX, a);
    xa_shift_imm(b, true, 5, "shr", XA_RDX, 1);
    xa_begin(b); xa_b(b, 0x48); xa_b(b, 0xB9); xa_u64(b, 0x5555555555555555ULL); xa_end(b, "movabs rcx, 0x5555555555555555");
    xa_alu64_rr(b, 0x21, "and", XA_RDX, XA_RCX);
    xa_alu64_rr(b, 0x29, "sub", a, XA_RDX);
    xa_begin(b); xa_b(b, 0x48); xa_b(b, 0xB9); xa_u64(b, 0x3333333333333333ULL); xa_end(b, "movabs rcx, 0x3333333333333333");
    xa_mov64(b, XA_RDX, a);
    xa_alu64_rr(b, 0x21, "and", a, XA_RCX);
    xa_shift_imm(b, true, 5, "shr", XA_RDX, 2);
    xa_alu64_rr(b, 0x21, "and", XA_RDX, XA_RCX);
    xa_alu64_rr(b, 0x01, "add", a, XA_RDX);
    xa_mov64(b, XA_RDX, a);
    xa_shift_imm(b, true, 5, "shr", XA_RDX, 4);
    xa_alu64_rr(b, 0x01, "add", a, XA_RDX);
    xa_begin(b); xa_b(b, 0x48); xa_b(b, 0xB9); xa_u64(b, 0x0f0f0f0f0f0f0f0fULL); xa_end(b, "movabs rcx, 0x0f0f0f0f0f0f0f0f");
    xa_alu64_rr(b, 0x21, "and", a, XA_RCX);
    xa_begin(b); xa_b(b, 0x48); xa_b(b, 0xB9); xa_u64(b, 0x0101010101010101ULL); xa_end(b, "movabs rcx, 0x0101010101010101");
    xa_imul64_rr(b, a, XA_RCX);
    xa_shift_imm(b, true, 5, "shr", a, 56);
#endif
    return;

  case JI_ADDI:
    if (a == rb) {
      if (i->imm != 0)
        xa_alu64_ri(b, 0, "add", a, i->imm);
    } else {
      xa_lea(b, a, rb, i->imm);
    }
    return;

  case JI_SUBI:
    if (a == rb) {
      if (i->imm != 0)
        xa_alu64_ri(b, 5, "sub", a, i->imm);
    } else {
      xa_lea(b, a, rb, -i->imm);
    }
    return;

  case JI_SHLI:
  case JI_SHRI:
  case JI_SARI: {
    int subop = i->op == JI_SHLI ? 4 : i->op == JI_SHRI ? 5 : 7;
    const char *nm = i->op == JI_SHLI ? "shl" : i->op == JI_SHRI ? "shr" : "sar";
    xa_mov64(b, a, rb);
    xa_shift_imm(b, true, subop, nm, a, i->imm);
    return;
  }

  case JI_CMP:
    if (i->b == JR_DIND || i->b == JR_DINT) {
      int32_t tag = i->b == JR_DIND ? DATA_TAG_IND : DATA_TAG_INT;
      xa_alu64_ri(b, 7, "cmp", a, tag);
    } else {
      xa_alu64_rr(b, 0x39, "cmp", a, rb);
    }
    return;

  case JI_CMPI:
    if (i->imm == 0) {
      xa_begin(b);
      xa_rex(b, true, a, 0, a);
      xa_b(b, 0x85);
      xa_modrm_reg(b, a, a);
      xa_end(b, "test %s, %s", xa_r64[a], xa_r64[a]);
    } else {
      xa_alu64_ri(b, 7, "cmp", a, i->imm);
    }
    return;

  case JI_CMNI:
    xa_alu64_ri(b, 7, "cmp", a, -i->imm);
    return;

  case JI_CMPIW:
    if (i->imm == 0) {
      xa_begin(b);
      xa_rex(b, false, a, 0, a);
      xa_b(b, 0x85);
      xa_modrm_reg(b, a, a);
      xa_end(b, "test %s, %s", xa_r32[a], xa_r32[a]);
    } else {
      xa_alu32_ri(b, 7, "cmp", a, i->imm);
    }
    return;

  case JI_SUBSIW:
    if (i->a == JR_SLICE && i->b == JR_SLICE) {
      xa_begin(b);
      if (i->imm == 1) {
        xa_b(b, 0xFF);
        xa_modrm_mem(b, 1, XA_RBP, ASM_ENG_GLOB_SLICE);
        xa_end(b, "dec dword ptr [rbp + %d]", (int)ASM_ENG_GLOB_SLICE);
      } else {
        xa_b(b, (i->imm >= -128 && i->imm <= 127) ? 0x83 : 0x81);
        xa_modrm_mem(b, 5, XA_RBP, ASM_ENG_GLOB_SLICE);
        if (i->imm >= -128 && i->imm <= 127)
          xa_b(b, (uint8_t)(int8_t)i->imm);
        else
          xa_u32(b, (uint32_t)i->imm);
        xa_end(b, "sub dword ptr [rbp + %d], %d", (int)ASM_ENG_GLOB_SLICE, i->imm);
      }
    } else {
      if (a != rb)
        xa_mov32(b, a, rb);
      xa_alu32_ri(b, 5, "sub", a, i->imm);
    }
    return;

  case JI_LOAD:
  case JI_LOADU:
    xa_load64(b, a, rb, i->imm);
    return;

  case JI_STORE:
    if (i->a == JR_DINT)
      xa_store64_imm(b, rb, i->imm, DATA_TAG_INT, "D_INT");
    else if (i->a == JR_DIND)
      xa_store64_imm(b, rb, i->imm, DATA_TAG_IND, "D_IND");
    else
      xa_store64(b, rb, i->imm, a);
    return;

  case JI_LOADM:
    switch (i->imm) {
    case 1:
      xa_begin(b);
      xa_rex(b, false, a, 0, rb);
      xa_b(b, 0x0F); xa_b(b, 0xB6);
      xa_modrm_mem(b, a, rb, 0);
      xa_end(b, "movzx %s, byte ptr [%s]", xa_r32[a], xa_r64[rb]);
      break;
    case 2:
      xa_begin(b);
      xa_rex(b, false, a, 0, rb);
      xa_b(b, 0x0F); xa_b(b, 0xB7);
      xa_modrm_mem(b, a, rb, 0);
      xa_end(b, "movzx %s, word ptr [%s]", xa_r32[a], xa_r64[rb]);
      break;
    case 4:
      xa_begin(b);
      xa_rex(b, false, a, 0, rb);
      xa_b(b, 0x8B);
      xa_modrm_mem(b, a, rb, 0);
      xa_end(b, "mov %s, dword ptr [%s]", xa_r32[a], xa_r64[rb]);
      break;
    case 8:
      xa_load64(b, a, rb, 0);
      break;
    case -1:
      xa_begin(b);
      xa_rex(b, true, a, 0, rb);
      xa_b(b, 0x0F); xa_b(b, 0xBE);
      xa_modrm_mem(b, a, rb, 0);
      xa_end(b, "movsx %s, byte ptr [%s]", xa_r64[a], xa_r64[rb]);
      break;
    case -2:
      xa_begin(b);
      xa_rex(b, true, a, 0, rb);
      xa_b(b, 0x0F); xa_b(b, 0xBF);
      xa_modrm_mem(b, a, rb, 0);
      xa_end(b, "movsx %s, word ptr [%s]", xa_r64[a], xa_r64[rb]);
      break;
    case -4:
      xa_begin(b);
      xa_rex(b, true, a, 0, rb);
      xa_b(b, 0x63);
      xa_modrm_mem(b, a, rb, 0);
      xa_end(b, "movsxd %s, dword ptr [%s]", xa_r64[a], xa_r64[rb]);
      break;
    default:
      jc_fail("JI_LOADM bad width");
    }
    return;

  case JI_STOREM:
    switch (i->imm) {
    case 1:
      xa_begin(b);
      if (a >= 4)
        xa_rex_force(b, false, a, 0, rb);
      else
        xa_rex(b, false, a, 0, rb);
      xa_b(b, 0x88);
      xa_modrm_mem(b, a, rb, 0);
      xa_end(b, "mov byte ptr [%s], %s", xa_r64[rb], xa_r8[a]);
      break;
    case 2:
      xa_begin(b);
      xa_b(b, 0x66);
      xa_rex(b, false, a, 0, rb);
      xa_b(b, 0x89);
      xa_modrm_mem(b, a, rb, 0);
      xa_end(b, "mov word ptr [%s], %s", xa_r64[rb], xa_r32[a]);
      break;
    case 4:
      xa_begin(b);
      xa_rex(b, false, a, 0, rb);
      xa_b(b, 0x89);
      xa_modrm_mem(b, a, rb, 0);
      xa_end(b, "mov dword ptr [%s], %s", xa_r64[rb], xa_r32[a]);
      break;
    case 8:
      xa_store64(b, rb, 0, a);
      break;
    default:
      jc_fail("JI_STOREM bad width");
    }
    return;

  case JI_PUSH:
    xa_alu64_ri(b, 5, "sub", stk, 8);
    xa_store64(b, stk, 0, a);
    return;

  case JI_POP:
    xa_load64(b, a, stk, 0);
    xa_alu64_ri(b, 0, "add", stk, 8);
    return;

  case JI_POP2:
    xa_load64(b, a, stk, 0);
    xa_load64(b, rb, stk, 8);
    xa_alu64_ri(b, 0, "add", stk, 16);
    return;

  case JI_CPUSH:                /* keep C stack 16-byte aligned (matches jit_checkpoint_frames) */
    xa_alu64_ri(b, 5, "sub", XA_RSP, 16);
    xa_store64(b, XA_RSP, 0, a);
    return;

  case JI_CPOP:
    xa_load64(b, a, XA_RSP, 0);
    xa_alu64_ri(b, 0, "add", XA_RSP, 16);
    return;

  case JI_CPOP2:
    if (i->a == JR_BASE && i->b == JR_LR && i->imm == 0) {
      /* EVALA_RET first half: pop rstk (r12); caller immediately emits JI_RET. */
      xa_begin(b);
      xa_rex(b, false, 0, 0, XA_R12);
      xa_b(b, (uint8_t)(0x58 | (XA_R12 & 7)));
      xa_end(b, "pop r12");
    } else {
      int off = i->imm ? i->imm : 16;
      xa_load64(b, a, XA_RSP, 0);
      xa_load64(b, rb, XA_RSP, 8);
      xa_alu64_ri(b, 0, "add", XA_RSP, off);
    }
    return;

  case JI_CSUB:
    xa_alu64_ri(b, 5, "sub", XA_RSP, i->imm);
    return;

  case JI_UNLINK_JF:
    /* Restore [rbp + ASM_ENG_JIT_FRAME_TOP] from [rsp] (jf_prev), pop 32B.
     * Uses mov [rsp] + add rsp, 32 (single rsp update, avoids pop+add stack-engine sync). */
    xa_load64(b, XA_RCX, XA_RSP, 0);
    xa_store64(b, XA_RBP, ASM_ENG_JIT_FRAME_TOP, XA_RCX);
    xa_alu64_ri(b, 0, "add", XA_RSP, 32);
    return;

  case JI_UBFXW:
    if (a != rb)
      xa_mov32(b, a, rb);
    if (i->imm > 0)
      xa_shift_imm(b, false, 5, "shr", a, i->imm);
    xa_alu32_ri(b, 4, "and", a, (int32_t)((1u << i->imm2) - 1));
    return;

  case JI_ANDIW_BITS:
    if (a != rb)
      xa_mov32(b, a, rb);
    xa_alu32_ri(b, 4, "and", a, (int32_t)((1u << i->imm) - 1));
    return;

  case JI_ORI1:
    if (a != rb)
      xa_mov64(b, a, rb);
    xa_alu64_ri(b, 1, "or", a, 1);
    return;

  case JI_BIC1:
    if (a != rb)
      xa_mov64(b, a, rb);
    xa_alu64_ri(b, 4, "and", a, -2);
    return;

  case JI_SHRIW:
    if (a != rb)
      xa_mov32(b, a, rb);
    if (i->imm > 0)
      xa_shift_imm(b, false, 5, "shr", a, i->imm);
    return;

  case JI_ADDSTKW:
    xa_mov32(b, XA_RCX, a);    /* guarantee zero-extension of low 32 bits */
    xa_begin(b);
    xa_rex(b, true, stk, XA_RCX, stk);
    xa_b(b, 0x8D);
    xa_modrm_sib(b, stk, stk, XA_RCX, 3);
    xa_end(b, "lea rbx, [rbx + rcx*8]");
    return;

  /* Floating point (SSE2, JF_0 = xmm0, JF_1 = xmm1). */
  case JI_FMOVTO:
    xa_mov_to_xmm(b, flt, i->a, rb);
    return;

  case JI_FMOVFROM:
    xa_mov_from_xmm(b, flt, a, i->b);
    return;

  case JI_FADD:
  case JI_FSUB:
  case JI_FMUL:
  case JI_FDIV: {
    uint8_t pfx = flt ? 0xF3 : 0xF2;
    uint8_t opc = i->op == JI_FADD ? 0x58 : i->op == JI_FSUB ? 0x5C :
                  i->op == JI_FMUL ? 0x59 : 0x5E;
    const char *nm = flt
      ? (i->op == JI_FADD ? "addss" : i->op == JI_FSUB ? "subss" : i->op == JI_FMUL ? "mulss" : "divss")
      : (i->op == JI_FADD ? "addsd" : i->op == JI_FSUB ? "subsd" : i->op == JI_FMUL ? "mulsd" : "divsd");
    int xa = i->a, xb = i->b, xc = i->c;
    if (xa == xb) {
      xa_sse_rr(b, pfx, opc, nm, xa, xc);
    } else if (xa == xc) {
      xa_sse_rr(b, pfx, 0x10, flt ? "movss" : "movsd", 2, xb);
      xa_sse_rr(b, pfx, opc, nm, 2, xc);
      xa_sse_rr(b, pfx, 0x10, flt ? "movss" : "movsd", xa, 2);
    } else {
      xa_sse_rr(b, pfx, 0x10, flt ? "movss" : "movsd", xa, xb);
      xa_sse_rr(b, pfx, opc, nm, xa, xc);
    }
    return;
  }

  case JI_FNEG:
    xa_mov_from_xmm(b, flt, XA_RCX, i->b);
    if (flt) {
      xa_alu32_ri(b, 6, "xor", XA_RCX, (int32_t)0x80000000u);
    } else {
      xa_begin(b);
      xa_b(b, 0x48); xa_b(b, 0x0F); xa_b(b, 0xBA);
      xa_modrm_reg(b, 7, XA_RCX);
      xa_b(b, 63);
      xa_end(b, "btc rcx, 63");
    }
    xa_mov_to_xmm(b, flt, i->a, XA_RCX);
    return;

  case JI_FRINTZ:
  case JI_FRINTM:
  case JI_FRINTP:
  case JI_FRINTN: {
    /* Baseline SSE2 IEEE-754 trunc/floor/ceil/rint (exact, preserves -0.0/Inf/NaN). */
    int xs = i->b, xd = i->a;
    int xtmp = (xs != 1 && xd != 1) ? 1 : (xs != 2 && xd != 2) ? 2 : 0;
    if (xd != xs)
      xa_sse_rr(b, flt ? 0xF3 : 0xF2, 0x10, flt ? "movss" : "movsd", xd, xs);
    xa_mov_from_xmm(b, flt, XA_RDX, xs);
    if (flt) {
      xa_mov32(b, XA_RCX, XA_RDX);
      xa_shift_imm(b, false, 4, "shl", XA_RCX, 1);
      xa_shift_imm(b, false, 5, "shr", XA_RCX, 24);
      xa_alu32_ri(b, 7, "cmp", XA_RCX, 150);   /* 127 + 23 */
    } else {
      xa_mov64(b, XA_RCX, XA_RDX);
      xa_shift_imm(b, true, 4, "shl", XA_RCX, 1);
      xa_shift_imm(b, true, 5, "shr", XA_RCX, 53);
      xa_alu32_ri(b, 7, "cmp", XA_RCX, 1075);  /* 1023 + 52 */
    }
    int l_big = b->nlines;
    xa_jcc_short(b, 0x3, "ae", 0);
    int j_big = b->len;
    xa_begin(b);
    xa_b(b, flt ? 0xF3 : 0xF2);
    xa_rex(b, true, XA_RCX, 0, xs);
    xa_b(b, 0x0F);
    xa_b(b, i->op == JI_FRINTN ? 0x2D : 0x2C);
    xa_modrm_reg(b, XA_RCX, xs);
    xa_end(b, "%s rcx, xmm%d",
           i->op == JI_FRINTN ? (flt ? "cvtss2si" : "cvtsd2si")
                              : (flt ? "cvttss2si" : "cvttsd2si"), xs);
    if (i->op == JI_FRINTM || i->op == JI_FRINTP) {
      xa_cvtsi2fp(b, flt, xtmp, XA_RCX);
      if (i->op == JI_FRINTM)
        xa_sse_rr(b, flt ? 0 : 0x66, 0x2E, flt ? "ucomiss" : "ucomisd", xtmp, xs);
      else
        xa_sse_rr(b, flt ? 0 : 0x66, 0x2E, flt ? "ucomiss" : "ucomisd", xs, xtmp);
      int l_adj = b->nlines;
      xa_jcc_short(b, 0x6, "be", 0);
      int j_adj = b->len;
      xa_alu64_ri(b, i->op == JI_FRINTM ? 5 : 0, i->op == JI_FRINTM ? "sub" : "add", XA_RCX, 1);
      xa_patch_short(b, j_adj, l_adj, "jbe");
    }
    xa_begin(b);
    xa_rex(b, true, XA_RCX, 0, XA_RCX);
    xa_b(b, 0x85);
    xa_modrm_reg(b, XA_RCX, XA_RCX);
    xa_end(b, "test rcx, rcx");
    int l_zero = b->nlines;
    xa_jcc_short(b, 0x4, "e", 0);
    int j_zero = b->len;
    xa_cvtsi2fp(b, flt, xd, XA_RCX);
    int l_done = b->nlines;
    xa_jmp_short(b, 0);
    int j_done = b->len;
    xa_patch_short(b, j_zero, l_zero, "je");
    if (flt) {
      xa_alu32_ri(b, 4, "and", XA_RDX, (int32_t)0x80000000u);
    } else {
      xa_shift_imm(b, true, 5, "shr", XA_RDX, 63);
      xa_shift_imm(b, true, 4, "shl", XA_RDX, 63);
    }
    xa_mov_to_xmm(b, flt, xd, XA_RDX);
    xa_patch_short(b, j_done, l_done, "jmp");
    xa_patch_short(b, j_big, l_big, "jae");
    return;
  }

  case JI_SCVTF:
    xa_cvtsi2fp(b, flt, i->a, rb);
    return;

  case JI_UCVTF: {
    /* Baseline SSE2 uint64 -> double/float (exact IEEE-754 round-to-nearest-even):
     *   if ((int64_t)rb >= 0) cvtsi2sd/ss xa, rb
     *   else { rcx = (rb >> 1) | (rb & 1); cvtsi2sd/ss xa, rcx; addsd/ss xa, xa; } */
    xa_begin(b);
    xa_rex(b, true, rb, 0, rb);
    xa_b(b, 0x85);
    xa_modrm_reg(b, rb, rb);
    xa_end(b, "test %s, %s", xa_r64[rb], xa_r64[rb]);
    int8_t pos_len = (int8_t)(5 + 2); /* cvtsi2s[sd] is always 5B (REX.W needed for 64-bit rb) + jmp short 2B */
    xa_jcc_short(b, 0x8, "s", pos_len);
    xa_cvtsi2fp(b, flt, i->a, rb);
    /* Neg branch length: mov rcx,rb (3) + mov rdx,rb (3) + shr rcx,1 (3) +
     * and edx,1 (3) + or rcx,rdx (3) + cvtsi2s[sd] xa,rcx (5) + adds[sd] xa,xa (4) = 24 B. */
    int neg_start = b->len + 2;
    xa_jmp_short(b, 24);
    xa_mov64(b, XA_RCX, rb);
    xa_mov64(b, XA_RDX, rb);
    xa_shift_imm(b, true, 5, "shr", XA_RCX, 1);
    xa_alu32_ri(b, 4, "and", XA_RDX, 1);
    xa_alu64_rr(b, 0x09, "or", XA_RCX, XA_RDX);
    xa_cvtsi2fp(b, flt, i->a, XA_RCX);
    xa_sse_rr(b, flt ? 0xF3 : 0xF2, 0x58, flt ? "addss" : "addsd", i->a, i->a);
    if (b->len - neg_start != 24)
      jc_fail("JI_UCVTF length mismatch");
    return;
  }

  case JI_FCVTZS:
    xa_begin(b);
    xa_b(b, flt ? 0xF3 : 0xF2);
    xa_rex(b, true, a, 0, i->b);
    xa_b(b, 0x0F);
    xa_b(b, 0x2C);
    xa_modrm_reg(b, a, i->b);
    xa_end(b, "%s %s, xmm%d", flt ? "cvttss2si" : "cvttsd2si", xa_r64[a], i->b);
    return;

  case JI_FCVT:
    /* To i->ty from the other type: flt => double->float (cvtsd2ss), dbl => float->double (cvtss2sd). */
    xa_sse_rr(b, flt ? 0xF2 : 0xF3, 0x5A, flt ? "cvtsd2ss" : "cvtss2sd", i->a, i->b);
    return;

  case JI_FCMP:
    xa_sse_rr(b, flt ? 0 : 0x66, 0x2E, flt ? "ucomiss" : "ucomisd", i->a, i->b);
    return;

  case JI_CHECK_RNF: {
    int off = (int)offsetof(struct engine, doing_rnf);
    xa_begin(b);
    xa_b(b, 0x80);
    xa_b(b, 0xBD); /* cmp byte ptr [rbp + disp32], 0 */
    xa_u32(b, (uint32_t)off);
    xa_b(b, 0);
    xa_end(b, "cmp byte ptr [rbp + 0x%x], 0 ; doing_rnf", off);
    int32_t rel = b->pass2 ? (int32_t)(ja_labels[i->imm] - (b->pc + b->len + 6)) : 0;
    xa_begin(b);
    xa_b(b, 0x0F);
    xa_b(b, 0x85);
    xa_u32(b, (uint32_t)rel);
    xa_end(b, "jne L%d", i->imm);
    return;
  }

  case JI_EV_SAVE:
    xa_store64(b, XA_RBP, (int)offsetof(struct engine, stack_ptr), XA_RBX);
    xa_store64(b, XA_RBP, (int)offsetof(struct engine, bump_ptr), XA_R14);
    xa_store64(b, XA_RBP, (int)offsetof(struct engine, bump_end), XA_R15);
    return;

  case JI_EV_LOAD:
    xa_load64(b, XA_RBX, XA_RBP, (int)offsetof(struct engine, stack_ptr));
    xa_load64(b, XA_R14, XA_RBP, (int)offsetof(struct engine, bump_ptr));
    xa_load64(b, XA_R15, XA_RBP, (int)offsetof(struct engine, bump_end));
    return;

  case JI_CCALL_ARG: {
    static const uint8_t xa_carg[6] = { XA_RDI, XA_RSI, XA_RDX, XA_RCX, XA_R8, XA_R9 };
    if (i->b == 0) {
      if (i->ty == 'd')
        xa_mov_to_xmm(b, false, i->a, XA_RAX);
      else if (i->ty == 'f')
        xa_mov_to_xmm(b, true, i->a, XA_RAX);
      else
        xa_mov64(b, xa_carg[i->a], XA_RAX);
    } else {
      if (i->ty == 'd' || i->ty == 'f') {
        bool f32 = (i->ty == 'f');
        xa_begin(b);
        xa_b(b, f32 ? 0xF3 : 0xF2);
        xa_b(b, 0x0F);
        xa_b(b, 0x10);
        xa_b(b, (uint8_t)(0x04 | ((i->a & 7) << 3)));
        xa_b(b, 0x24); /* SIB: [rsp] */
        xa_end(b, "%s xmm%d, %s ptr [rsp]", f32 ? "movss" : "movsd", i->a, f32 ? "dword" : "qword");
      } else {
        xa_load64(b, xa_carg[i->a], XA_RSP, 0);
      }
      xa_alu64_ri(b, 0, "add", XA_RSP, 16);
    }
    return;
  }

  case JI_CCALL_RET:
    if (i->ty == 'd') {
      xa_mov_from_xmm(b, false, XA_RAX, 0);
    } else if (i->ty == 'f') {
      xa_mov_from_xmm(b, true, XA_RAX, 0);
    } else if (i->ty == 'i') {
      xa_begin(b);
      xa_b(b, 0x48);
      xa_b(b, 0x63);
      xa_b(b, 0xC0);
      xa_end(b, "movsxd rax, eax");
    } else {
      xa_mov32(b, XA_RAX, XA_RAX);
    }
    return;

  default:
    jc_fail("bad instruction");
  }
}

/* Two-pass byte assembler.  Returns total code bytes in *code.
 * Pre-reserves the destination address in jc_eng->jit_chunks so JI_JMP_ABS /
 * JI_CALL_ABS can emit direct 5-byte rel32 branches whenever within +/-2 GB. */
static int
ja_assemble(const struct jc_insn *is, int n, int nlabels, uint8_t **code)
{
  ja_offs = jc_alloc((n + 1) * sizeof(int));
  ja_labels = jc_alloc((nlabels + 1) * sizeof(int));
  for (int l = 0; l < nlabels; l++)
    ja_labels[l] = -1;

  /* Pre-reserve destination chunk before Pass 1 so ja_base is exact.
   * Fast path: current chunk has >= n * JA_MAXBYTES free (O(1), >99% of calls). */
  struct jit_chunk *cur = jc_eng->jit_chunks;
  size_t need = (size_t)n * JA_MAXBYTES;
  if (!cur || need > cur->jk_size - cur->jk_used) {
    ja_base = 0;
    int max_pc = 0;
    for (int i = 0; i < n; i++) {
      if (is[i].op != JI_LABEL) {
        struct xa_buf b = { .out = NULL, .pc = max_pc, .len = 0, .pass2 = false, .lines = NULL };
        xa_emit(&b, &is[i]);
        max_pc += b.len;
      }
    }
    need = (size_t)max_pc;
  }
  const char *err = "out of memory";
  void *dest = jit_code_reserve_try(jc_eng, need, &err);
  if (!dest)
    jc_fail(err);
  ja_base = (uintptr_t)dest;

  /* Pass 1: compute exact byte offset of every instruction and label using ja_base. */
  int pc = 0;
  for (int i = 0; i < n; i++) {
    ja_offs[i] = pc;
    if (is[i].op == JI_LABEL) {
      ja_labels[is[i].imm] = pc;
    } else {
      struct xa_buf b = { .out = NULL, .pc = pc, .len = 0, .pass2 = false, .lines = NULL };
      xa_emit(&b, &is[i]);
      pc += b.len;
    }
  }
  ja_offs[n] = pc;

  for (int i = 0; i < n; i++)
    if ((is[i].op == JI_B || is[i].op == JI_BCOND || is[i].op == JI_TBZW ||
         is[i].op == JI_TBNZW || is[i].op == JI_CHECK_RNF) &&
        ja_labels[is[i].imm] < 0)
      jc_fail("missing label");

  /* Pass 2: emit machine code bytes. */
  uint8_t *out = jc_alloc((size_t)pc + JA_MAXBYTES);
  for (int i = 0; i < n; i++) {
    if (is[i].op == JI_LABEL)
      continue;
    struct xa_buf b = { .out = out + ja_offs[i], .pc = ja_offs[i], .len = 0, .pass2 = true, .lines = NULL };
    xa_emit(&b, &is[i]);
    if (ja_offs[i] + b.len != ja_offs[i + 1])
      jc_fail("x86-64 pass size mismatch");
  }
  *code = out;
  return pc;
}

/* List instruction i, after ja_assemble. */
static void
ja_list_insn(FILE *f, const struct jc_insn *is, int i)
{
  if (is[i].op == JI_LABEL) {
    fprintf(f, "L%d:\n", is[i].imm);
    return;
  }
  uint8_t bytes[JA_MAXBYTES];
  struct xa_line lines[JA_MAXLINES];
  struct xa_buf b = {
    .out = bytes, .pc = ja_offs[i], .len = 0, .pass2 = true,
    .lines = lines, .nlines = 0
  };
  xa_emit(&b, &is[i]);
  for (int k = 0; k < b.nlines; k++) {
    struct xa_line *l = &lines[k];
    fprintf(f, "  %04x:", (unsigned)(ja_offs[i] + l->off));
    for (int j = 0; j < 10; j++) {
      if (j < l->len)
        fprintf(f, " %02x", bytes[l->off + j]);
      else
        fprintf(f, "   ");
    }
    fprintf(f, "  %s\n", l->txt);
  }
}

/* No literal pool on x86-64. */
static void
ja_list_pool(FILE *f)
{
  (void)f;
}
