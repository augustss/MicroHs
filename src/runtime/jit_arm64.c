/* Copyright 2026 Lennart Augustsson
 * See LICENSE file for full license.
 */
/*
 * The ARM64 backend of the JIT: it turns the instructions of jit.c into
 * machine code, and into text for the listing (+RTS -dj).
 * This file is included by jit.c, which has the instructions (struct jc_insn).
 *
 * Each instruction is one machine instruction, except
 *  - JI_LABEL, which is none;
 *  - JI_LI, which loads a constant: a movz (or a movn, when most halfwords are
 *    0xffff) for one halfword, and a movk for each other halfword that this
 *    did not get right.  A constant that would take more than two
 *    instructions is loaded from the literal pool instead.
 * The literal pool follows the code, 8 byte aligned (the code starts on a
 * page), and has each constant once.
 */

/* The machine registers. */
static const uint8_t ja_reg[JR_NUM] = {
  [JR_R0] = 0, [JR_R1] = 1, [JR_R2] = 2,
  [JR_T0] = 8, [JR_T1] = 9, [JR_T2] = 10, [JR_T3] = 11,
  [JR_BASE] = 19, [JR_STK] = 20, [JR_LIMIT] = 21, [JR_SLICE] = 22,
  [JR_BUMP] = 23, [JR_BEND] = 24, [JR_DINT] = 27, [JR_DIND] = 28,
  [JR_LR] = 30,
};

/* The condition codes.  After an fcmp, eq, mi, ls, gt, and ge are false when
 * an operand is a NaN, and ne is true, as for the C comparisons in the
 * runtime.  (lt and le are true for a NaN, so < and <= use mi and ls.) */
static const struct { uint8_t code; const char *name; } ja_cond[JC_NUMCOND] = {
  [JC_EQ] = { 0, "eq" }, [JC_NE] = { 1, "ne" },
  [JC_HS] = { 2, "hs" }, [JC_LO] = { 3, "lo" }, [JC_HI] = { 8, "hi" }, [JC_LS] = { 9, "ls" },
  [JC_GE] = { 10, "ge" }, [JC_LT] = { 11, "lt" }, [JC_GT] = { 12, "gt" }, [JC_LE] = { 13, "le" },
  [JC_FEQ] = { 0, "eq" }, [JC_FNE] = { 1, "ne" },
  [JC_FLT] = { 4, "mi" }, [JC_FLE] = { 9, "ls" }, [JC_FGT] = { 12, "gt" }, [JC_FGE] = { 10, "ge" },
};

#define JA_TXT 80               /* the size of the text of an instruction */
#define JA_MAXLI 4              /* the most instructions of a JI_LI */

/* The name of a register, for the listing of the blocks. */
static const char *
ja_regname(int r)
{
  static char buf[4][8];
  static int k;
  char *s = buf[k++ & 3];
  snprintf(s, sizeof buf[0], "x%d", ja_reg[r]);
  return s;
}

/* The instructions that load the constant w into machine register rd.
 * Returns their number; ws and txt (if not NULL) get the instructions. */
static int
ja_movimm(int rd, uint64_t w, uint32_t *ws, char (*txt)[JA_TXT])
{
  int nz = 0, no = 0;           /* the number of halfwords that are not 0, and not 0xffff */
  for (int i = 0; i < 4; i++) {
    uint32_t h = (uint32_t)(w >> (16 * i)) & 0xFFFF;
    nz += h != 0;
    no += h != 0xFFFF;
  }
  bool neg = no < nz;           /* start with a movn */
  uint32_t skip = neg ? 0xFFFF : 0;
  int n = 0;
  for (int i = 0; i < 4; i++) {
    uint32_t h = (uint32_t)(w >> (16 * i)) & 0xFFFF;
    if (h == skip && !(i == 0 && (neg ? no : nz) == 0))
      continue;
    uint32_t base = n > 0 ? 0xF2800000 : neg ? 0x92800000 : 0xD2800000;
    uint32_t v = n == 0 && neg ? h ^ 0xFFFF : h;
    if (ws)
      ws[n] = base | ((uint32_t)i << 21) | (v << 5) | (uint32_t)rd;
    if (txt) {
      char sh[16] = "";
      if (i > 0)
        snprintf(sh, sizeof sh, ", lsl #%d", 16 * i);
      snprintf(txt[n], JA_TXT, "%s x%d, #0x%x%s", n > 0 ? "movk" : neg ? "movn" : "movz", rd, v, sh);
    }
    n++;
  }
  return n;
}

/* Constants that take more than two instructions to build go in the literal pool. */
static bool
ja_in_pool(uint64_t w)
{
  return ja_movimm(0, w, 0, 0) > 2;
}

/* The state of the assembly of a function, which the listing uses. */
static int      *ja_offs;       /* the offset of each instruction, in bytes */
static int      *ja_labels;     /* the offset of each label, in words */
static uint64_t *ja_pool;       /* the constants in the literal pool, */
static const char **ja_poolcmt; /*   and their comments */
static int       ja_npool;
static int       ja_poolstart;  /* the offset of the pool */
static int       ja_total;      /* the number of words of code, without the pool */
static uintptr_t ja_base;       /* destination runtime address of assembled code */

static int
ja_pool_index(uint64_t w)
{
  for (int i = 0; i < ja_npool; i++)
    if (ja_pool[i] == w)
      return i;
  return -1;
}

static void
ja_pool_add(uint64_t w, const char *cmt)
{
  int k = ja_pool_index(w);
  if (k < 0) {
    k = ja_npool++;
    ja_pool[k] = w;
    ja_poolcmt[k] = "";
  }
  if (!ja_poolcmt[k][0])
    ja_poolcmt[k] = cmt;        /* the first comment there is */
}

/* True if target can be reached from ja_base + pc*4 via a direct 26-bit b/bl. */
static bool
ja_rel26_ok(int pc, uint64_t target, int32_t *out_off)
{
  if (!ja_base || (target & 3) != 0)
    return false;
  int64_t diff = (int64_t)(uintptr_t)target - (int64_t)(ja_base + (uintptr_t)pc * 4);
  int64_t off = diff >> 2;
  if (off < -0x2000000 || off > 0x1FFFFFF)
    return false;
  if (out_off)
    *out_off = (int32_t)off;
  return true;
}

/* The number of words of an instruction at word offset pc. */
static int
ja_size(const struct jc_insn *i, int pc)
{
  switch (i->op) {
  case JI_LABEL:
    return 0;
  case JI_LI:
    return ja_in_pool(i->imm64) ? 1 : ja_movimm(0, i->imm64, 0, 0);
  case JI_JMP_ABS:
  case JI_CALL_ABS:
  case JI_CCALL_CALL:
    if (ja_rel26_ok(pc, i->imm64, NULL))
      return 1;
    return (ja_in_pool(i->imm64) ? 1 : ja_movimm(0, i->imm64, 0, 0)) + 1;
  case JI_UNLINK_JF:
  case JI_CHECK_RNF:
    return 2;
  case JI_EV_SAVE:
  case JI_EV_LOAD:
    return 4;
  case JI_CCALL_ARG:
    return (i->b == 0 && i->ty == 'g' && i->a == 0) ? 0 : 1;
  default:
    return 1;
  }
}

static const char *
ja_fp(int ty, int r)
{
  static char buf[4][8];
  static int k;
  char *s = buf[k++ & 3];
  snprintf(s, sizeof buf[0], "%c%d", ty == JT_FLT ? 's' : 'd', r);
  return s;
}

/* Encode the instruction at offset pc (in words).  Returns the number of
 * words; ws gets them, and txt (if not NULL) their text. */
static int
ja_encode(const struct jc_insn *i, int pc, uint32_t *ws, char (*txt)[JA_TXT])
{
#define TXT(...) do { if (txt) snprintf(txt[0], JA_TXT, __VA_ARGS__); } while (0)
#define RANGE(c) do { if (!(c)) jc_fail("offset out of range"); } while (0)
  uint32_t a = ja_reg[i->a], b = ja_reg[i->b], c = ja_reg[i->c], d = ja_reg[i->d];
  uint32_t imm = (uint32_t)i->imm;
  uint32_t stk = ja_reg[JR_STK];
  uint32_t fty = i->ty == JT_FLT ? 0 : 0x00400000;      /* the ftype field */
  bool flt = i->ty == JT_FLT;
  uint32_t w = 0;
  static const struct { uint32_t opc; const char *name; } arith3[] = {
    [JI_ADD] = { 0x8B000000, "add" }, [JI_SUB] = { 0xCB000000, "sub" }, [JI_MUL] = { 0x9B007C00, "mul" },
    [JI_SDIV] = { 0x9AC00C00, "sdiv" }, [JI_UDIV] = { 0x9AC00800, "udiv" },
    [JI_AND] = { 0x8A000000, "and" }, [JI_OR] = { 0xAA000000, "orr" }, [JI_XOR] = { 0xCA000000, "eor" },
    [JI_SHL] = { 0x9AC02000, "lsl" }, [JI_SHR] = { 0x9AC02400, "lsr" }, [JI_SAR] = { 0x9AC02800, "asr" },
  };
  static const struct { uint32_t opc; const char *name; } fp3[] = {
    [JI_FADD] = { 0x2800, "fadd" }, [JI_FSUB] = { 0x3800, "fsub" },
    [JI_FMUL] = { 0x0800, "fmul" }, [JI_FDIV] = { 0x1800, "fdiv" },
  };

  switch (i->op) {
  case JI_LABEL:
    return 0;
  case JI_LI:
    if (ja_in_pool(i->imm64)) {
      int off = ja_poolstart + 2 * ja_pool_index(i->imm64) - pc;
      RANGE(off >= -0x40000 && off < 0x40000);
      ws[0] = 0x58000000 | (((uint32_t)off & 0x7FFFF) << 5) | a;
      TXT("ldr x%u, =0x%"PRIx64"%s%s", a, i->imm64, i->cmt[0] ? " ; " : "", i->cmt);
      return 1;
    } else {
      int n = ja_movimm((int)a, i->imm64, ws, txt);
      if (txt && i->cmt[0]) {
        size_t l = strlen(txt[n - 1]);
        snprintf(txt[n - 1] + l, JA_TXT - l, " ; %s", i->cmt);
      }
      return n;
    }
  case JI_B: {
    int off = ja_labels[i->imm] - pc;
    w = 0x14000000 | ((uint32_t)off & 0x03FFFFFF);
    TXT("b L%d", i->imm);
    break;
  }
  case JI_BCOND: {
    int off = ja_labels[i->imm] - pc;
    RANGE(off >= -0x40000 && off < 0x40000);
    w = 0x54000000 | (((uint32_t)off & 0x7FFFF) << 5) | ja_cond[i->a].code;
    TXT("b.%s L%d", ja_cond[i->a].name, i->imm);
    break;
  }
  case JI_TBZW:
  case JI_TBNZW: {
    int off = ja_labels[i->imm] - pc;
    RANGE(off >= -0x2000 && off < 0x2000 && i->imm2 >= 0 && i->imm2 < 32);
    w = (i->op == JI_TBZW ? 0x36000000 : 0x37000000) | ((uint32_t)i->imm2 << 19) | (((uint32_t)off & 0x3FFF) << 5) | a;
    TXT("%s w%u, #%d, L%d", i->op == JI_TBZW ? "tbz" : "tbnz", a, i->imm2, i->imm);
    break;
  }
  case JI_BR:
    w = 0xD61F0000 | (a << 5);
    TXT("br x%u", a);
    break;
  case JI_BLR:
    w = 0xD63F0000 | (a << 5);
    TXT("blr x%u", a);
    break;
  case JI_JMP_ABS:
  case JI_CALL_ABS:
  case JI_CCALL_CALL: {
    bool is_call = (i->op == JI_CALL_ABS || i->op == JI_CCALL_CALL);
    int32_t rel;
    if (ja_rel26_ok(pc, i->imm64, &rel)) {
      ws[0] = (is_call ? 0x94000000u : 0x14000000u) | ((uint32_t)rel & 0x03FFFFFFu);
      TXT("%s 0x%"PRIx64"%s%s", is_call ? "bl" : "b", i->imm64, i->cmt[0] ? " ; " : "", i->cmt);
      return 1;
    }
    /* Fallback when target is outside +/-128 MB: use x16 (IP0) for C calls so
     * GPR arg x2 is preserved, or x2 (JR_R2) for runtime helper calls/jumps. */
    uint32_t r2 = (i->op == JI_CCALL_CALL) ? 16u : ja_reg[JR_R2];
    int n;
    if (ja_in_pool(i->imm64)) {
      int off = ja_poolstart + 2 * ja_pool_index(i->imm64) - pc;
      RANGE(off >= -0x40000 && off < 0x40000);
      ws[0] = 0x58000000u | (((uint32_t)off & 0x7FFFFu) << 5) | r2;
      TXT("ldr x%u, =0x%"PRIx64"%s%s", r2, i->imm64, i->cmt[0] ? " ; " : "", i->cmt);
      n = 1;
    } else {
      n = ja_movimm((int)r2, i->imm64, ws, txt);
      if (txt && i->cmt[0]) {
        size_t l = strlen(txt[n - 1]);
        snprintf(txt[n - 1] + l, JA_TXT - l, " ; %s", i->cmt);
      }
    }
    ws[n] = (is_call ? 0xD63F0000u : 0xD61F0000u) | (r2 << 5);
    if (txt)
      snprintf(txt[n], JA_TXT, "%s x%u", is_call ? "blr" : "br", r2);
    return n + 1;
  }
  case JI_RET:
    w = 0xD65F03C0;
    TXT("ret");
    break;
  case JI_MOV:
    w = 0xAA0003E0 | (b << 16) | a;
    TXT("mov x%u, x%u", a, b);
    break;
  case JI_MOVW:                 /* clears the upper half */
    w = 0x2A0003E0 | (b << 16) | a;
    TXT("mov w%u, w%u", a, b);
    break;
  case JI_ADD: case JI_SUB: case JI_MUL: case JI_SDIV: case JI_UDIV:
  case JI_AND: case JI_OR: case JI_XOR: case JI_SHL: case JI_SHR: case JI_SAR:
    w = arith3[i->op].opc | (c << 16) | (b << 5) | a;
    TXT("%s x%u, x%u, x%u", arith3[i->op].name, a, b, c);
    break;
  case JI_MSUB:                 /* a := d - b * c */
    w = 0x9B008000 | (c << 16) | (d << 10) | (b << 5) | a;
    TXT("msub x%u, x%u, x%u, x%u", a, b, c, d);
    break;
  case JI_NEG:
    w = 0xCB0003E0 | (b << 16) | a;
    TXT("neg x%u, x%u", a, b);
    break;
  case JI_NOT:
    w = 0xAA2003E0 | (b << 16) | a;
    TXT("mvn x%u, x%u", a, b);
    break;
  case JI_CLZ:
    w = 0xDAC01000u | (b << 5) | a;
    TXT("clz x%u, x%u", a, b);
    break;
  case JI_CTZ:
    ws[0] = 0xDAC00000u | (b << 5) | a;
    ws[1] = 0xDAC01000u | (a << 5) | a;
    if (txt) {
      snprintf(txt[0], JA_TXT, "rbit x%u, x%u", a, b);
      snprintf(txt[1], JA_TXT, "clz x%u, x%u", a, a);
    }
    return 2;
  case JI_POPCNT:
    ws[0] = 0x9E670000u | (b << 5);
    ws[1] = 0x0E205800u;
    ws[2] = 0x0E31B800u;
    ws[3] = 0x9E660000u | a;
    if (txt) {
      snprintf(txt[0], JA_TXT, "fmov d0, x%u", b);
      snprintf(txt[1], JA_TXT, "cnt v0.8b, v0.8b");
      snprintf(txt[2], JA_TXT, "addv b0, v0.8b");
      snprintf(txt[3], JA_TXT, "fmov x%u, d0", a);
    }
    return 4;
  case JI_ADDI:
    RANGE(i->imm >= 0 && i->imm < 4096);
    w = 0x91000000 | (imm << 10) | (b << 5) | a;
    TXT("add x%u, x%u, #%d", a, b, i->imm);
    break;
  case JI_SUBI:
    RANGE(i->imm >= 0 && i->imm < 4096);
    w = 0xD1000000 | (imm << 10) | (b << 5) | a;
    TXT("sub x%u, x%u, #%d", a, b, i->imm);
    break;
  case JI_SHLI:
    RANGE(i->imm > 0 && i->imm < 64);
    w = 0xD3400000 | ((64u - imm) << 16) | ((63u - imm) << 10) | (b << 5) | a;
    TXT("lsl x%u, x%u, #%d", a, b, i->imm);
    break;
  case JI_SHRI:
    RANGE(i->imm > 0 && i->imm < 64);
    w = 0xD340FC00 | (imm << 16) | (b << 5) | a;
    TXT("lsr x%u, x%u, #%d", a, b, i->imm);
    break;
  case JI_SARI:
    RANGE(i->imm > 0 && i->imm < 64);
    w = 0x9340FC00 | (imm << 16) | (b << 5) | a;
    TXT("asr x%u, x%u, #%d", a, b, i->imm);
    break;
  case JI_CMP:
    w = 0xEB00001F | (b << 16) | (a << 5);
    TXT("cmp x%u, x%u", a, b);
    break;
  case JI_CMPI:
    RANGE(i->imm >= 0 && i->imm < 4096);
    w = 0xF100001F | (imm << 10) | (a << 5);
    TXT("cmp x%u, #%d", a, i->imm);
    break;
  case JI_CMNI:
    RANGE(i->imm >= 0 && i->imm < 4096);
    w = 0xB100001F | (imm << 10) | (a << 5);
    TXT("cmn x%u, #%d", a, i->imm);
    break;
  case JI_CMPIW:
    RANGE(i->imm >= 0 && i->imm < 4096);
    w = 0x7100001F | (imm << 10) | (a << 5);
    TXT("cmp w%u, #%d", a, i->imm);
    break;
  case JI_SUBSIW:
    RANGE(i->imm >= 0 && i->imm < 4096);
    w = 0x71000000 | (imm << 10) | (b << 5) | a;
    TXT("subs w%u, w%u, #%d", a, b, i->imm);
    break;
  case JI_LOAD:
    RANGE(i->imm >= 0 && i->imm % 8 == 0 && i->imm <= 32760);
    w = 0xF9400000 | ((imm / 8) << 10) | (b << 5) | a;
    if (i->imm == 0)
      TXT("ldr x%u, [x%u]", a, b);
    else
      TXT("ldr x%u, [x%u, #%d]", a, b, i->imm);
    break;
  case JI_LOADU:                /* an unscaled, possibly negative, offset */
    RANGE(i->imm >= -256 && i->imm < 256);
    w = 0xF8400000 | ((imm & 0x1FF) << 12) | (b << 5) | a;
    TXT("ldur x%u, [x%u, #%d]", a, b, i->imm);
    break;
  case JI_STORE:
    RANGE(i->imm >= 0 && i->imm % 8 == 0 && i->imm <= 32760);
    w = 0xF9000000 | ((imm / 8) << 10) | (b << 5) | a;
    if (i->imm == 0)
      TXT("str x%u, [x%u]", a, b);
    else
      TXT("str x%u, [x%u, #%d]", a, b, i->imm);
    break;
  case JI_LOADM:
    switch (i->imm) {
    case 1:  w = 0x39400000 | (b << 5) | a; TXT("ldrb w%u, [x%u]", a, b); break;
    case 2:  w = 0x79400000 | (b << 5) | a; TXT("ldrh w%u, [x%u]", a, b); break;
    case 4:  w = 0xB9400000 | (b << 5) | a; TXT("ldr w%u, [x%u]", a, b); break;
    case 8:  w = 0xF9400000 | (b << 5) | a; TXT("ldr x%u, [x%u]", a, b); break;
    case -1: w = 0x39800000 | (b << 5) | a; TXT("ldrsb x%u, [x%u]", a, b); break;
    case -2: w = 0x79800000 | (b << 5) | a; TXT("ldrsh x%u, [x%u]", a, b); break;
    case -4: w = 0xB9800000 | (b << 5) | a; TXT("ldrsw x%u, [x%u]", a, b); break;
    default: jc_fail("JI_LOADM bad width");
    }
    break;
  case JI_STOREM:
    switch (i->imm) {
    case 1: w = 0x39000000 | (b << 5) | a; TXT("strb w%u, [x%u]", a, b); break;
    case 2: w = 0x79000000 | (b << 5) | a; TXT("strh w%u, [x%u]", a, b); break;
    case 4: w = 0xB9000000 | (b << 5) | a; TXT("str w%u, [x%u]", a, b); break;
    case 8: w = 0xF9000000 | (b << 5) | a; TXT("str x%u, [x%u]", a, b); break;
    default: jc_fail("JI_STOREM bad width");
    }
    break;
  case JI_PUSH:
    w = 0xF81F8C00 | (stk << 5) | a;
    TXT("str x%u, [x%u, #-8]!", a, stk);
    break;
  case JI_POP:
    w = 0xF8408400 | (stk << 5) | a;
    TXT("ldr x%u, [x%u], #8", a, stk);
    break;
  case JI_POP2:
    w = 0xA8C10000 | (b << 10) | (stk << 5) | a;
    TXT("ldp x%u, x%u, [x%u], #16", a, b, stk);
    break;
  case JI_CPUSH:                /* the C stack stays 16 byte aligned */
    w = 0xA9BF7FE0 | a;
    TXT("stp x%u, xzr, [sp, #-16]!", a);
    break;
  case JI_CPOP:
    w = 0xA8C17FE0 | a;
    TXT("ldp x%u, xzr, [sp], #16", a);
    break;
  case JI_CPOP2: {
    uint32_t off = i->imm ? (uint32_t)i->imm : 16;
    RANGE((off & 7) == 0 && off >= 16 && off <= 504);
    w = 0xA8C003E0 | ((off / 8) << 15) | (b << 10) | a;
    TXT("ldp x%u, x%u, [sp], #%u", a, b, off);
    break;
  }
  case JI_UNLINK_JF:
    /* Pop +16..+47 (8B load matching L_jit_evala's 8B str) and unlink via pinned x26 (reng). */
    ws[0] = 0xF8400400u | ((32u & 0x1FFu) << 12) | (31u << 5) | 9u;
    ws[1] = 0xF9000000u | (((uint32_t)ASM_ENG_JIT_FRAME_TOP / 8u) << 10) | (26u << 5) | 9u;
    if (txt) {
      snprintf(txt[0], JA_TXT, "ldr x9, [sp], #32");
      snprintf(txt[1], JA_TXT, "str x9, [x26, #%d]", (int)ASM_ENG_JIT_FRAME_TOP);
    }
    return 2;
  case JI_UBFXW:
    w = 0x53000000 | (imm << 16) | ((imm + (uint32_t)i->imm2 - 1) << 10) | (b << 5) | a;
    TXT("ubfx w%u, w%u, #%d, #%d", a, b, i->imm, i->imm2);
    break;
  case JI_ANDIW_BITS:
    RANGE(i->imm >= 1 && i->imm <= 31);
    w = 0x12000000 | ((imm - 1) << 10) | (b << 5) | a;
    TXT("and w%u, w%u, #0x%x", a, b, (1u << i->imm) - 1);
    break;
  case JI_ORI1:
    w = 0xB2400000 | (b << 5) | a;
    TXT("orr x%u, x%u, #1", a, b);
    break;
  case JI_BIC1:
    w = 0x927FF800 | (b << 5) | a;
    TXT("and x%u, x%u, #~1", a, b);
    break;
  case JI_SHRIW:
    w = 0x53007C00 | (imm << 16) | (b << 5) | a;
    TXT("lsr w%u, w%u, #%d", a, b, i->imm);
    break;
  case JI_ADDSTKW:
    w = 0x8B204000 | (a << 16) | (3 << 10) | (stk << 5) | stk;
    TXT("add x%u, x%u, w%u, uxtw #3", stk, stk, a);
    break;
  /* Floating point: i->ty is the type, and the registers are the numbers
   * of floating point registers, or machine registers (a, b). */
  case JI_FMOVTO:               /* F[i->a] := b */
    w = (flt ? 0x1E270000 : 0x9E670000) | (b << 5) | i->a;
    TXT("fmov %s, %c%u", ja_fp(i->ty, i->a), flt ? 'w' : 'x', b);
    break;
  case JI_FMOVFROM:             /* a := F[i->b]; a Float clears the upper half */
    w = (flt ? 0x1E260000 : 0x9E660000) | ((uint32_t)i->b << 5) | a;
    TXT("fmov %c%u, %s", flt ? 'w' : 'x', a, ja_fp(i->ty, i->b));
    break;
  case JI_FADD: case JI_FSUB: case JI_FMUL: case JI_FDIV:
    w = 0x1E200000 | fty | fp3[i->op].opc | ((uint32_t)i->c << 16) | ((uint32_t)i->b << 5) | i->a;
    TXT("%s %s, %s, %s", fp3[i->op].name, ja_fp(i->ty, i->a), ja_fp(i->ty, i->b), ja_fp(i->ty, i->c));
    break;
  case JI_FNEG:
    w = 0x1E214000 | fty | ((uint32_t)i->b << 5) | i->a;
    TXT("fneg %s, %s", ja_fp(i->ty, i->a), ja_fp(i->ty, i->b));
    break;
  case JI_FRINTN:
    w = 0x1E244000 | fty | ((uint32_t)i->b << 5) | i->a;
    TXT("frintn %s, %s", ja_fp(i->ty, i->a), ja_fp(i->ty, i->b));
    break;
  case JI_FRINTP:
    w = 0x1E24C000 | fty | ((uint32_t)i->b << 5) | i->a;
    TXT("frintp %s, %s", ja_fp(i->ty, i->a), ja_fp(i->ty, i->b));
    break;
  case JI_FRINTM:
    w = 0x1E254000 | fty | ((uint32_t)i->b << 5) | i->a;
    TXT("frintm %s, %s", ja_fp(i->ty, i->a), ja_fp(i->ty, i->b));
    break;
  case JI_FRINTZ:
    w = 0x1E25C000 | fty | ((uint32_t)i->b << 5) | i->a;
    TXT("frintz %s, %s", ja_fp(i->ty, i->a), ja_fp(i->ty, i->b));
    break;
  case JI_SCVTF: case JI_UCVTF: /* F[i->a] := b, a 64 bit integer */
    w = (i->op == JI_SCVTF ? 0x9E220000 : 0x9E230000) | fty | (b << 5) | i->a;
    TXT("%s %s, x%u", i->op == JI_SCVTF ? "scvtf" : "ucvtf", ja_fp(i->ty, i->a), b);
    break;
  case JI_FCVTZS:               /* a := F[i->b], rounding towards 0 */
    w = 0x9E380000 | fty | ((uint32_t)i->b << 5) | a;
    TXT("fcvtzs x%u, %s", a, ja_fp(i->ty, i->b));
    break;
  case JI_FCVT:                 /* F[i->a] := F[i->b], to type i->ty from the other type */
    w = (flt ? 0x1E624000 : 0x1E22C000) | ((uint32_t)i->b << 5) | i->a;
    TXT("fcvt %s, %s", ja_fp(i->ty, i->a), ja_fp(flt ? JT_DBL : JT_FLT, i->b));
    break;
  case JI_FCMP:
    w = 0x1E202000 | fty | ((uint32_t)i->b << 16) | ((uint32_t)i->a << 5);
    TXT("fcmp %s, %s", ja_fp(i->ty, i->a), ja_fp(i->ty, i->b));
    break;
  case JI_CHECK_RNF: {
    _Static_assert(offsetof(struct engine, doing_rnf) < 4096, "doing_rnf fits in ARM64 ldrb imm12");
    uint32_t off = (uint32_t)offsetof(struct engine, doing_rnf);
    int loff = ja_labels[i->imm] - (pc + 1);
    RANGE(loff >= -0x40000 && loff < 0x40000);
    ws[0] = 0x39400000u | (off << 10) | (26u << 5) | 9u;
    ws[1] = 0x35000000u | (((uint32_t)loff & 0x7FFFFu) << 5) | 9u;
    if (txt) {
      snprintf(txt[0], JA_TXT, "ldrb w9, [x26, #0x%x] ; doing_rnf", off);
      snprintf(txt[1], JA_TXT, "cbnz w9, L%d", i->imm);
    }
    return 2;
  }
  case JI_EV_SAVE:
  case JI_EV_LOAD: {
    bool is_load = (i->op == JI_EV_LOAD);
    uint32_t op64 = is_load ? 0xF9400000u : 0xF9000000u;
    uint32_t op32 = is_load ? 0xB9400000u : 0xB9000000u;
    const char *mn = is_load ? "ldr" : "str";
    uint32_t osp = (uint32_t)offsetof(struct engine, stack_ptr);
    uint32_t obp = (uint32_t)offsetof(struct engine, bump_ptr);
    uint32_t obe = (uint32_t)offsetof(struct engine, bump_end);
    uint32_t osl = (uint32_t)offsetof(struct engine, glob_slice);
    ws[0] = op64 | ((osp / 8) << 10) | (26u << 5) | 20u;
    ws[1] = op64 | ((obp / 8) << 10) | (26u << 5) | 23u;
    ws[2] = op64 | ((obe / 8) << 10) | (26u << 5) | 24u;
    ws[3] = op32 | ((osl / 4) << 10) | (26u << 5) | 22u;
    if (txt) {
      snprintf(txt[0], JA_TXT, "%s x20, [x26, #%u] ; EV_%s", mn, osp, is_load ? "LOAD" : "SAVE");
      snprintf(txt[1], JA_TXT, "%s x23, [x26, #%u]", mn, obp);
      snprintf(txt[2], JA_TXT, "%s x24, [x26, #%u]", mn, obe);
      snprintf(txt[3], JA_TXT, "%s w22, [x26, #%u]", mn, osl);
    }
    return 4;
  }
  case JI_CCALL_ARG: {
    uint32_t r = i->a;
    if (i->b == 0) {
      if (i->ty == 'd') {
        w = 0x9E670000u | r;
        TXT("fmov d%u, x0", r);
      } else if (i->ty == 'f') {
        w = 0x1E270000u | r;
        TXT("fmov s%u, w0", r);
      } else if (r == 0) {
        return 0;
      } else {
        w = 0xAA0003E0u | r;
        TXT("mov x%u, x0", r);
      }
    } else {
      if (i->ty == 'd') {
        w = 0xFC4107E0u | r;
        TXT("ldr d%u, [sp], #16", r);
      } else if (i->ty == 'f') {
        w = 0xBC4107E0u | r;
        TXT("ldr s%u, [sp], #16", r);
      } else {
        w = 0xF84107E0u | r;
        TXT("ldr x%u, [sp], #16", r);
      }
    }
    break;
  }
  case JI_CCALL_RET:
    if (i->ty == 'd') {
      w = 0x9E660000u;
      TXT("fmov x0, d0");
    } else if (i->ty == 'f') {
      w = 0x1E260000u;
      TXT("fmov w0, s0");
    } else if (i->ty == 'i') {
      w = 0x93407C00u;
      TXT("sxtw x0, w0");
    } else {
      w = 0x2A0003E0u;
      TXT("mov w0, w0");
    }
    break;
  default:
    jc_fail("bad instruction");
  }
  ws[0] = w;
  return 1;
#undef TXT
#undef RANGE
}

/* Assemble the n instructions, which use the labels 0..nlabels-1.
 * Pre-reserves the destination address in jc_eng->jit_chunks so JI_JMP_ABS /
 * JI_CALL_ABS can emit direct 4-byte b/bl rel26 whenever within +/-128 MB.
 * Returns the number of bytes, and the code in *code. */
static int
ja_assemble(const struct jc_insn *is, int n, int nlabels, uint8_t **code)
{
  ja_offs = jc_alloc((n + 1) * sizeof(int));
  ja_labels = jc_alloc((nlabels + 1) * sizeof(int));
  ja_pool = jc_alloc((n + 1) * sizeof(uint64_t));
  ja_poolcmt = jc_alloc((n + 1) * sizeof(char *));
  ja_npool = 0;
  for (int l = 0; l < nlabels; l++)
    ja_labels[l] = -1;

  /* Pre-reserve destination chunk before Pass 1 so ja_base is exact.
   * Fast path: current chunk has >= (n * 5 + 1) words free (O(1), >99% of calls). */
  struct jit_chunk *cur = jc_eng->jit_chunks;
  size_t need = (size_t)(n * 5 + 1) * sizeof(uint32_t);
  if (!cur || need > cur->jk_size - cur->jk_used) {
    ja_base = 0;
    int max_pc = 0, max_pool = 0;
    for (int i = 0; i < n; i++) {
      if ((is[i].op == JI_LI || is[i].op == JI_JMP_ABS ||
           is[i].op == JI_CALL_ABS || is[i].op == JI_CCALL_CALL) &&
          ja_in_pool(is[i].imm64))
        max_pool++;
      max_pc += ja_size(&is[i], max_pc);
    }
    need = (size_t)(max_pc + (max_pool ? max_pc % 2 + 2 * max_pool : 0)) * sizeof(uint32_t);
  }
  const char *err = "out of memory";
  void *dest = jit_code_reserve_try(jc_eng, need, &err);
  if (!dest)
    jc_fail(err);
  ja_base = (uintptr_t)dest;

  int pc = 0;
  for (int i = 0; i < n; i++) {
    ja_offs[i] = pc * 4;
    if (is[i].op == JI_LABEL) {
      ja_labels[is[i].imm] = pc;
    } else if (is[i].op == JI_LI && ja_in_pool(is[i].imm64)) {
      ja_pool_add(is[i].imm64, is[i].cmt);
    } else if ((is[i].op == JI_JMP_ABS || is[i].op == JI_CALL_ABS || is[i].op == JI_CCALL_CALL) &&
               !ja_rel26_ok(pc, is[i].imm64, NULL) && ja_in_pool(is[i].imm64)) {
      ja_pool_add(is[i].imm64, is[i].cmt);
    }
    pc += ja_size(&is[i], pc);
  }
  ja_offs[n] = pc * 4;
  ja_total = pc;
  ja_poolstart = ja_npool ? pc + pc % 2 : pc;
  for (int i = 0; i < n; i++)
    if ((is[i].op == JI_B || is[i].op == JI_BCOND || is[i].op == JI_TBZW ||
         is[i].op == JI_TBNZW || is[i].op == JI_CHECK_RNF) &&
        ja_labels[is[i].imm] < 0)
      jc_fail("missing label");

  int nwords = ja_poolstart + 2 * ja_npool;
  uint32_t *ws = jc_alloc((nwords + JA_MAXLI) * sizeof(uint32_t));
  for (int i = 0; i < n; i++) {
    int p = ja_offs[i] / 4;
    int k = ja_encode(&is[i], p, &ws[p], 0);
    if ((p + k) * 4 != ja_offs[i + 1])
      jc_fail("arm64 pass size mismatch");
  }
  if (ja_npool && ja_total % 2)
    ws[ja_total] = 0;           /* pool alignment */
  for (int k = 0; k < ja_npool; k++) {
    ws[ja_poolstart + 2 * k] = (uint32_t)ja_pool[k];
    ws[ja_poolstart + 2 * k + 1] = (uint32_t)(ja_pool[k] >> 32);
  }
  *code = (uint8_t *)ws;
  return nwords * (int)sizeof(uint32_t);
}

/* Format one assembled instruction for the +RTS -dj listing. */
static void
ja_list_line(FILE *f, int off, uint32_t w, const char *txt)
{
  fprintf(f, "  %04x: %08x    %s\n", (unsigned)off * 4, w, txt);
}

/* List instruction i, after ja_assemble. */
static void
ja_list_insn(FILE *f, const struct jc_insn *is, int i)
{
  uint32_t ws[JA_MAXLI];
  char txt[JA_MAXLI][JA_TXT];
  if (is[i].op == JI_LABEL) {
    fprintf(f, "L%d:\n", is[i].imm);
    return;
  }
  int pc = ja_offs[i] / 4;
  int n = ja_encode(&is[i], pc, ws, txt);
  for (int k = 0; k < n; k++)
    ja_list_line(f, pc + k, ws[k], txt[k]);
}

/* List the literal pool. */
static void
ja_list_pool(FILE *f)
{
  char txt[JA_TXT];
  if (ja_npool && ja_total % 2)
    ja_list_line(f, ja_total, 0, ".word 0 (pool alignment)");
  for (int k = 0; k < ja_npool; k++) {
    snprintf(txt, sizeof txt, ".quad 0x%"PRIx64"%s%s", ja_pool[k], ja_poolcmt[k][0] ? " ; " : "", ja_poolcmt[k]);
    ja_list_line(f, ja_poolstart + 2 * k, (uint32_t)ja_pool[k], txt);
    ja_list_line(f, ja_poolstart + 2 * k + 1, (uint32_t)(ja_pool[k] >> 32), "");
  }
}
