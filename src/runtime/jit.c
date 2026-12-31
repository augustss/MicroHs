/* Copyright 2026 Lennart Augustsson
 * See LICENSE file for full license.
 */
/*
 * The JIT compiler: it compiles a function value to machine code.
 * This file is included by eval.c; see doc/JIT.md for an overview of the
 * pipeline, runtime integration, and backend interface.
 *
 * The steps:
 *  1. extract.c copies the code of the function out of the graph.
 *  2. The copy is turned into combinator expressions (jc_prog): the nodes that
 *     are used more than once are definitions, and the nodes where the copy
 *     stopped are references to the graph.
 *  3. The combinators are decompiled to lambda expressions by reducing them
 *     symbolically (jc_dec), as Mhs.Reflect does.
 *  4. Each function is lambda lifted (jc_lift_tail): the code generator only
 *     has a case, a let, or a lambda in tail position, so the others become
 *     functions of their own.
 *  5. The code generator (jc_tail etc) makes a list of blocks for a function:
 *     small operations with operands, such as ALLOC_BLOCK 3 or
 *     OVERWRITE_REDEX 2.
 *  6. Each block is expanded to instructions for an abstract machine with
 *     the registers of the assembly evaluator (jc_expand).
 *  7. The backend (jit_arm64.c) assembles the instructions to machine code.
 * The result is a D_JIT node, see struct jit_desc; the evaluator jumps to its
 * code when it is at the head of a spine.
 *
 * A block is not known to the backend, so a new backend only needs the
 * instructions.  A block can later be made an instruction of its own, to
 * give a backend the chance to do it better.
 *
 * +RTS -dj prints what is compiled: the lambda expression, the blocks, and
 * for each block its machine code.
 *
 * There must be no garbage collection during a compilation, since the
 * extracted code refers to nodes of the graph.  So a compilation does not
 * evaluate anything, and it allocates at most JC_MAX_NODES nodes, which the
 * caller checks that there is room for.
 * A compilation that fails leaves no trace, and compile returns its argument.
 */
#define JC_LIMIT      4000      /* the most application nodes of a function, see extract.c */
#define JC_INLINE     10        /* a shared node with at most this many application nodes is not a definition */
#define JC_MIN_WORK   2         /* fewer combinator reductions than this, and no recursion: too small for -j */
#define JC_MAX_NODES  16384     /* the most nodes a compilation allocates: its functions, and the graphs of the lifted ones */
#define JC_CHUNK      ((size_t)1 << 16)

#if !defined(WANT_BOUNDSCHECK)
#define WANT_BOUNDSCHECK 0      /* bounds-check A.read/A.write in JIT code */
#endif

#define JD_EXTRACT    1         /* extracted combinator graph */
#define JD_DECOMPILE  2         /* decompiled lambda expression */
#define JD_COMMUTE    4         /* after commuting case conversion */
#define JD_LIFT       8         /* lambda-lifted functions */
#define JD_ABSTR      16        /* abstract assembly */
#define JD_ASM        32        /* assembly + machine code */
#define JD_DEFAULT    (JD_DECOMPILE | JD_COMMUTE | JD_LIFT | JD_ABSTR | JD_ASM)

int jit_debug = 0;              /* +RTS -dj[mask] */
int jit_show = 0;               /* +RTS -jj: flash *JIT* on stderr during compilation */

/*****************************************************************************/
/* Memory, which is all freed after a compilation, and failure. */

struct jc_chunk { struct jc_chunk *next; size_t used, size; };
static struct jc_chunk *jc_chunks;
static struct engine *jc_eng;   /* engine being compiled for (protected by jit_mtx) */
static jmp_buf jc_failed;
static const char *jc_why;      /* why the compilation failed */
static int jc_nodes;            /* the number of nodes the compilation has allocated */
static bool jc_no_ticks;        /* do not compile a function with ticks */
static int jc_min_work;         /* skip non-recursive functions with fewer combinator reductions */
static int jc_debug;            /* debug output bit mask for current compilation */
static long jc_nred;            /* combinator reductions performed by jc_dec */

static NORETURN void
jc_fail(const char *why)
{
  jc_why = why;
  MHS_LONGJMP(jc_failed, 1);
}

/* Allocate zeroed memory. */
static void *
jc_alloc(size_t n)
{
  n = (n + 7) & ~(size_t)7;
  struct jc_chunk *c = jc_chunks;
  if (!c || c->used + n > c->size) {
    size_t size = n > JC_CHUNK ? n : JC_CHUNK;
    c = MALLOC(sizeof(struct jc_chunk) + size);
    if (!c)
      jc_fail("out of memory");
    c->next = jc_chunks;
    c->used = 0;
    c->size = size;
    jc_chunks = c;
  }
  void *p = (char *)(c + 1) + c->used;
  c->used += n;
  memset(p, 0, n);
  return p;
}

static void
jc_free_all(void)
{
  while (jc_chunks) {
    struct jc_chunk *c = jc_chunks;
    jc_chunks = c->next;
    FREE_SZ(c, sizeof(struct jc_chunk) + c->size);
  }
}

/*****************************************************************************/
/* The instructions, for a machine with the registers of the assembly
 * evaluator, a stack for nodes (the stack of the evaluator), the C stack,
 * and condition flags.  The backend turns them into machine code. */

enum jc_reg {
  JR_R0,                        /* a node to evaluate, the value of an evaluation, or an unboxed value */
  JR_R1,                        /* a new cell; on entry the struct jit_desc */
  JR_R2,                        /* the address of a runtime helper */
  JR_T0, JR_T1, JR_T2, JR_T3,   /* temporaries */
  JR_BASE,                      /* the stack pointer when the evaluator was entered; the spine is above it */
  JR_STK,                       /* the stack pointer; the stack grows down */
  JR_LIMIT,                     /* the stack limit */
  JR_SLICE,                     /* the count down of the time slice, 32 bits */
  JR_BUMP, JR_BEND,             /* the run of free cells */
  JR_DINT, JR_DIND,             /* the tag words of an Int and of an indirection */
  JR_LR,                        /* the return address */
  JR_NUM
};
enum { JF_0, JF_1 };            /* the floating point registers */

/* The types of unboxed values.  An unboxed value is kept in a register: an
 * Int or an Int64 as it is, a Double as its bits, and a Float as its bits in
 * the low half.  The upper half of a Float is undefined, as it is in a Float
 * value node made by the runtime, which only sets the low half.
 * A Word or a Char is like an Int, and uses the same primitives, except for
 * the unsigned ones; a Word64 is like an Int64.
 * An Int64 is computed like an Int, but its value node has its own tag. */
enum jc_ty { JT_INT, JT_INT64, JT_DBL, JT_FLT, JT_PTR, JT_ARR, JT_FORPTR, JT_FUNPTR };
static const char *const jc_tyname[] = { "INT", "INT64", "DBL", "FLT", "PTR", "ARR", "FORPTR", "FUNPTR" };
static const enum node_tag jc_tytag[] = { D_INT, D_INT64, D_DBL, D_FLT32, D_PTR, D_ARR, D_FORPTR, D_FUNPTR };

/* The conditions of a branch, after a compare of integers, signed and
 * unsigned, and of floating point numbers.  The latter are false when an
 * operand is a NaN, except JC_FNE, as for the C comparisons in the runtime. */
enum jc_cond {
  JC_EQ, JC_NE, JC_LT, JC_LE, JC_GT, JC_GE, JC_LO, JC_LS, JC_HI, JC_HS,
  JC_FEQ, JC_FNE, JC_FLT, JC_FLE, JC_FGT, JC_FGE,
  JC_NUMCOND
};

/* a, b, c, and d are registers, imm an immediate, an offset, or a label. */
enum jc_iop {
  JI_LABEL,                     /* the label imm is here */
  JI_LI,                        /* a := imm64 */
  JI_B,                         /* jump to the label imm */
  JI_BCOND,                     /* jump to the label imm if the condition a holds */
  JI_TBZW, JI_TBNZW,            /* jump to the label imm if bit imm2 of low 32 bits of a is 0/1 */
  JI_BR, JI_BLR, JI_RET,        /* jump to, call, the address in a; return */
  JI_JMP_ABS, JI_CALL_ABS,      /* direct jump/call to absolute address imm64 (rel32 if in range) */
  JI_MOV,                       /* a := b */
  JI_MOVW,                      /* a := the low 32 bits of b */
  JI_ADD, JI_SUB, JI_MUL, JI_SDIV, JI_UDIV, JI_SREM, JI_UREM, JI_AND, JI_OR, JI_XOR,
  JI_SHL, JI_SHR, JI_SAR,       /* a := b op c */
  JI_MSUB,                      /* a := d - b * c */
  JI_NEG, JI_NOT,               /* a := op b */
  JI_CLZ, JI_CTZ, JI_POPCNT,    /* a := clz/ctz/popcount of 64-bit b */
  JI_ADDI, JI_SUBI,             /* a := b op imm */
  JI_SHLI, JI_SHRI, JI_SARI,    /* a := b shift imm (1..63) */
  JI_CMP,                       /* compare a and b */
  JI_CMPI,                      /* compare a and imm */
  JI_CMNI,                      /* compare a and -imm */
  JI_CMPIW,                     /* compare the low 32 bits of a and imm */
  JI_SUBSIW,                    /* the low 32 bits: a := b - imm, and compare the result with 0 */
  JI_LOAD, JI_LOADU,            /* a := [b + imm]; LOADU for a small negative offset */
  JI_STORE,                     /* [b + imm] := a */
  JI_LOADM,                     /* a := *(width/signed)[b]; imm in {1,2,4,8,-1,-2,-4} */
  JI_STOREM,                    /* *(width)[b] := a; imm in {1,2,4,8} */
  JI_PUSH, JI_POP,              /* push a on, pop a off, the stack */
  JI_POP2,                      /* pop a, and then b */
  JI_CPUSH, JI_CPOP, JI_CPOP2,  /* push a on, pop a (or a, b) off, the C stack */
  JI_CSUB,                      /* rsp -= imm (reserve C-stack space) */
  JI_UNLINK_JF,                 /* unlink struct jit_frame from [reng + JIT_FRAME_TOP] & pop 32B */
  JI_UBFXW,                     /* a := the imm2 bits of b from bit imm */
  JI_ANDIW_BITS,                /* a := the low imm bits of b (1..31) */
  JI_ORI1,                      /* a := b | 1 (64-bit) */
  JI_BIC1,                      /* a := b & ~1 (64-bit) */
  JI_SHRIW,                     /* a := the low 32 bits of b, shifted right imm */
  JI_ADDSTKW,                   /* pop as many entries as the low 32 bits of a */
  /* Floating point, of type ty.  F is a floating point register. */
  JI_FMOVTO,                    /* F a := the bits b */
  JI_FMOVFROM,                  /* a := the bits of F b */
  JI_FADD, JI_FSUB, JI_FMUL, JI_FDIV, /* F a := F b op F c */
  JI_FNEG,                      /* F a := - F b */
  JI_FRINTZ, JI_FRINTM, JI_FRINTP, JI_FRINTN, /* F a := trunc/floor/ceil/rint(F b) */
  JI_SCVTF, JI_UCVTF,           /* F a := the signed, unsigned, integer b */
  JI_FCVTZS,                    /* a := F b as an integer, rounded towards 0 */
  JI_FCVT,                      /* F a := F b, which is of the other floating point type */
  JI_FCMP,                      /* compare F a and F b */
  /* Direct unsafe C calls (IO.performIO (^foo ...)). */
  JI_CHECK_RNF,                 /* branch to label imm if eng->doing_rnf != 0 (clobbers JR_T1) */
  JI_EV_SAVE,                   /* flush pinned evaluator regs to eng before a C call */
  JI_EV_LOAD,                   /* reload pinned evaluator regs from eng after a C call */
  JI_CCALL_ARG,                 /* load C ABI arg a (ty='d'/'f'/'g') from JR_R0 (b=0) or C stack (b=1) */
  JI_CCALL_CALL,                /* call C function imm64 (rel branch or scratch reg x16/r11) */
  JI_CCALL_RET                  /* convert C return value of type ty ('d'/'f'/'i'/'u') into JR_R0 */
};

struct jc_insn {
  uint8_t     op;               /* enum jc_iop */
  uint8_t     a, b, c, d;
  uint8_t     ty;               /* enum jc_ty */
  int         imm, imm2;
  uint64_t    imm64;            /* JI_LI */
  const char *cmt;              /* JI_LI: a comment for the listing */
};

#if defined(__aarch64__)
#include "jit_arm64.c"
#elif defined(__x86_64__) && !defined(_WIN32)
#include "jit_x86_64.c"
#else
#error "no JIT backend for this machine"
#endif

/*****************************************************************************/
/* Lambda expressions. */

/* A variable is a kind and a number; its name is only for the listing. */
enum { JV_X, JV_SELF, JV_DEF, JV_REDEX, JV_WHNF, JV_CYCLE, JV_DEPTH, JV_LIFT, JV_FFI };
#define JC_MKVAR(k, i) (((k) << 24) | (i))
#define JC_NOVAR (-1)

static const char *
jc_varname(int v)
{
  static const char *const fmt[] = {
    [JV_X] = "x%d", [JV_SELF] = "self", [JV_DEF] = "_%d",
    /* where the copy of the graph stopped, see extract.c */
    [JV_REDEX] = "redex_%d", [JV_WHNF] = "whnf_%d", [JV_CYCLE] = "cycle_%d", [JV_DEPTH] = "depth_%d",
    /* made by the lambda lifting */
    [JV_LIFT] = "__jit_lift_%d", [JV_FFI] = "__jit_ffi_%d",
  };
  static char buf[8][32];
  static int k;
  char *s = buf[k++ & 7];
  snprintf(s, sizeof buf[0], fmt[v >> 24], v & 0xFFFFFF);
  return s;
}

enum jc_ekind {
  JE_VAR,                       /* var */
  JE_LAM,                       /* \ var -> a */
  JE_APP,                       /* a b */
  JE_LIT,                       /* an Int, Int64, Double, or Float: its type ty and bits, and its node */
  JE_PRIM,                      /* a combinator or a primitive: its node */
  JE_CON,                       /* a constructor: its node */
  JE_FFI,                       /* a foreign function: its node */
  JE_TICK,                      /* a tick: its node */
  JE_CASE,                      /* case a of arms; _ -> b; there is no default if b is null; node is its combinator */
  JE_LET1,                      /* let var = a in b, not recursive */
  JE_LETREC                     /* let var = a in var, recursive */
};

struct jc_exp {
  uint8_t        kind;          /* enum jc_ekind */
  uint8_t        ty;            /* enum jc_ty */
  int            var;
  int            narms;
  struct jc_exp *a, *b;
  struct jc_arm *arms;
  NODEPTR        node;
  uint64_t       bits;
};

/* An arm of a case: C_k_n vars -> rhs */
struct jc_arm {
  int            k, n;          /* the constructor number, and its number of fields */
  int           *vars;
  struct jc_exp *rhs;
};

static struct jc_exp *
jc_exp(int kind)
{
  struct jc_exp *e = jc_alloc(sizeof(struct jc_exp));
  e->kind = (uint8_t)kind;
  return e;
}

static struct jc_exp *
jc_var(int v)
{
  struct jc_exp *e = jc_exp(JE_VAR);
  e->var = v;
  return e;
}

static struct jc_exp *
jc_app(struct jc_exp *f, struct jc_exp *a)
{
  struct jc_exp *e = jc_exp(JE_APP);
  e->a = f;
  e->b = a;
  return e;
}

static struct jc_exp *
jc_apps(struct jc_exp *f, struct jc_exp **as, int n)
{
  for (int i = 0; i < n; i++)
    f = jc_app(f, as[i]);
  return f;
}

/* f v0 ... v{n-1} */
static struct jc_exp *
jc_app_vars(struct jc_exp *f, const int *vs, int n)
{
  for (int i = 0; i < n; i++)
    f = jc_app(f, jc_var(vs[i]));
  return f;
}

/* \ v0 ... v{n-1} -> b */
static struct jc_exp *
jc_lams(const int *vs, int n, struct jc_exp *b)
{
  for (int i = n; i-- > 0; ) {
    struct jc_exp *e = jc_exp(JE_LAM);
    e->var = vs[i];
    e->a = b;
    b = e;
  }
  return b;
}

static struct jc_exp *
jc_let(int kind, int v, struct jc_exp *rhs, struct jc_exp *body)
{
  struct jc_exp *e = jc_exp(kind);
  e->var = v;
  e->a = rhs;
  e->b = body;
  return e;
}

/* The number of parameters of a function, and its body. */
static int
jc_peel_lams(struct jc_exp *e, struct jc_exp **body)
{
  int n = 0;
  for (; e->kind == JE_LAM; e = e->a)
    n++;
  *body = e;
  return n;
}

/* The n parameters of a function. */
static int *
jc_params(struct jc_exp *e, int n)
{
  int *vs = jc_alloc((size_t)(n + 1) * sizeof(int));
  for (int i = 0; i < n; i++, e = e->a)
    vs[i] = e->var;
  return vs;
}

/* The head of an application, and the number of arguments. */
static struct jc_exp *
jc_head(struct jc_exp *e, int *n)
{
  for (*n = 0; e->kind == JE_APP; e = e->a)
    (*n)++;
  return e;
}

/* The arguments of an application with n arguments, with room for extra more. */
static struct jc_exp **
jc_args(struct jc_exp *e, int n, int extra)
{
  struct jc_exp **as = jc_alloc((size_t)(n + extra + 4) * sizeof(struct jc_exp *));
  for (int i = n; i-- > 0; e = e->a)
    as[i] = e->b;
  return as;
}

/* The tag of a combinator or primitive. */
static INLINE enum node_tag
jc_tag(struct jc_exp *e)
{
  return get_VIRT_TAG(e->node);
}

/* Is the expression op a b, for a primitive op? */
static bool
jc_prim2(struct jc_exp *e, enum node_tag *op, struct jc_exp **a, struct jc_exp **b)
{
  if (e->kind != JE_APP || e->a->kind != JE_APP || e->a->a->kind != JE_PRIM)
    return false;
  *op = jc_tag(e->a->a);
  *a = e->a->b;
  *b = e->b;
  return true;
}

/* Is the expression op a, for a primitive op? */
static bool
jc_prim1(struct jc_exp *e, enum node_tag *op, struct jc_exp **a)
{
  if (e->kind != JE_APP || e->a->kind != JE_PRIM)
    return false;
  *op = jc_tag(e->a);
  *a = e->b;
  return true;
}

/*****************************************************************************/
/* The extracted code as combinator expressions, as Mhs.Extract.extractionProg:
 * the root is self when the code refers to it.  A copied node that is used
 * more than once is a definition, _i, where i is its entry, unless it is
 * small (which Mhs.Extract does not do).  A reference is a free variable,
 * e.g., redex_i, which is bound to its node in the environment, except for a
 * literal value.
 *
 * A definition is a function of its own, which the code calls through the
 * evaluator, and the decompiler does not see what it is where it is used.
 * A copied node is a partial application, i.e., a value, so having it in
 * every place that uses it repeats code, but no evaluation.  That is done
 * for a node of at most JC_INLINE application nodes, counting the small
 * shared nodes inside it, so the expression is at most 2 * JC_INLINE + 1
 * times the size of the extracted code. */

/* What a variable is to the code generator. */
enum { JN_PARAM, JN_SLOT, JN_DIRECT, JN_REF, JN_JOIN };
struct jc_env {
  struct jc_env *next;
  int            var;
  uint8_t        kind;
  bool           ev;            /* known to be evaluated */
  int            ix;
  int            lbl;           /* join label for JN_JOIN */
  NODEPTR        ref;
};

struct jc_def { int var; struct jc_exp *exp; NODEPTR orig; };  /* orig is its node in the graph */

static int *jc_uses;            /* the number of uses of each entry by the copies */
static int *jc_sizes;           /* jc_entry_size of each entry, 0 if it is not known yet */

static struct jc_env *
jc_bind_ref(struct jc_env *env, int v, NODEPTR ref)
{
  struct jc_env *e = jc_alloc(sizeof(struct jc_env));
  e->next = env;
  e->var = v;
  e->kind = JN_REF;
  e->ref = ref;
  return e;
}

/* The number of application nodes of the entry with everything that it
 * uses in it, up to JC_INLINE + 1.  The references are not counted: they
 * are variables.  (The copies other than the root have no cycles, see
 * extract.c.)
 * A node that uses the root, i.e., the function itself, counts as large.
 * Where such a node is lazy, e.g., the field of a constructor, it would be
 * a lifted function with the function as a parameter, one for each place.
 * With the benchmark ExprEval, where \ a b -> self a b (a == 0) is used in
 * 6 such places, that took 8% more instructions. */
static int
jc_entry_size(int i)
{
  if (i == 0 || (i > 0 && jx[i].kind == JX_COPY && jx[i].starts_cycle))
    return JC_INLINE + 1;
  if (i < 0 || jx[i].kind != JX_COPY)
    return 0;
  if (!jc_sizes[i]) {
    int n = 1 + jc_entry_size(jx[i].fun.index);
    if (n <= JC_INLINE)
      n += jc_entry_size(jx[i].arg.index);
    jc_sizes[i] = n > JC_INLINE ? JC_INLINE + 1 : n;
  }
  return jc_sizes[i];
}

/* Is the entry a definition? */
static bool
jc_shared(int i)
{
  return i != 0 && jx[i].kind == JX_COPY &&
         (jx[i].starts_cycle || (jc_uses[i] > 1 && jc_entry_size(i) > JC_INLINE));
}

static int
jc_entry_var(int i)
{
  static const int kinds[] = {
    [JX_COPY] = JV_DEF, [JX_DATA] = JV_WHNF, [JX_REDEX] = JV_REDEX, [JX_CYCLE] = JV_CYCLE, [JX_CUT] = JV_DEPTH,
  };
  return i == 0 ? JC_MKVAR(JV_SELF, 0) : JC_MKVAR(kinds[jx[i].kind], i);
}

/* Is the node an Int, Int64, Double, or Float?  Then return its unboxed value. */
static bool
jc_literal(NODEPTR n, int *ty, uint64_t *bits)
{
  if (is_VIRT(n) || is_AP(FUN(n)) || is_COMPACT2_fun(FUN(n)))
    return false;
  switch (get_DATA_TAG(FUN(n))) {
  case D_INT:
    *ty = JT_INT;
    *bits = (uint64_t)GETVALUE(n);
    return true;
  case D_INT64:
    *ty = JT_INT64;
    *bits = (uint64_t)GETINT64VALUE(n);
    return true;
  case D_DBL: {
    flt64_t d = GETDBLVALUE(n);
    *ty = JT_DBL;
    memcpy(bits, &d, sizeof d);
    return true;
  }
  case D_FLT32: {
    flt32_t f = GETFLTVALUE(n);
    uint32_t w;
    *ty = JT_FLT;
    memcpy(&w, &f, sizeof f);
    *bits = w;
    return true;
  }
  default:
    return false;
  }
}

/* A leaf of the copy: a combinator, primitive, constructor, foreign function, or tick. */
static struct jc_exp *
jc_leaf(NODEPTR p)
{
  struct jc_exp *e;
  if (is_VIRT(p)) {
    e = jc_exp(get_VIRT_TAG(p) == V_CONSTR ? JE_CON : JE_PRIM);
  } else if (get_DATA_TAG(FUN(p)) == D_TICK) {
    /* The code does not count the tick, which is fine for compile, but not
     * for a program that is run to get the counts. */
    if (jc_no_ticks)
      jc_fail("it has a tick");
    e = jc_exp(JE_TICK);
  } else {
    e = jc_exp(JE_FFI);
  }
  e->node = p;
  return e;
}

static struct jc_exp *jc_entry_exp(int i);

static struct jc_exp *
jc_opnd(struct jx_opnd o)
{
  if (o.index < 0)
    return jc_leaf(o.leaf);
  if (o.index == 0 || jc_shared(o.index))
    return jc_var(jc_entry_var(o.index));
  return jc_entry_exp(o.index);
}

static struct jc_exp *
jc_entry_exp(int i)
{
  if (jx[i].kind == JX_COPY) {
    struct jc_exp *f = jc_opnd(jx[i].fun);
    return jc_app(f, jc_opnd(jx[i].arg));
  }
  int ty;
  uint64_t bits;
  if (jx[i].kind == JX_DATA && jc_literal(jx[i].orig, &ty, &bits)) {
    struct jc_exp *e = jc_exp(JE_LIT);
    e->ty = (uint8_t)ty;
    e->bits = bits;
    e->node = jx[i].orig;
    return e;
  }
  return jc_var(jc_entry_var(i));
}

/* The definitions (first self, if the code refers to it), the body, and the
 * environment with the references. */
static struct jc_def *
jc_prog(int *ndefs, struct jc_exp **body, struct jc_env **env)
{
  jc_uses = jc_alloc((size_t)jx_n * sizeof(int));
  jc_sizes = jc_alloc((size_t)jx_n * sizeof(int));
  int n = 0;
  for (int i = 0; i < jx_n; i++) {
    if (jx[i].kind != JX_COPY)
      continue;
    if (jx[i].fun.index >= 0) jc_uses[jx[i].fun.index]++;
    if (jx[i].arg.index >= 0) jc_uses[jx[i].arg.index]++;
  }
  bool recursive = jc_uses[0] > 0;
  for (int i = 1; i < jx_n; i++)
    n += jc_shared(i);
  struct jc_def *defs = jc_alloc((size_t)(n + 2) * sizeof(struct jc_def));
  n = 0;
  if (recursive)
    defs[n++] = (struct jc_def){ jc_entry_var(0), jc_entry_exp(0), jx[0].orig };
  for (int i = 1; i < jx_n; i++)
    if (jc_shared(i))
      defs[n++] = (struct jc_def){ jc_entry_var(i), jc_entry_exp(i), jx[i].orig };
  *ndefs = n;
  *body = recursive ? jc_var(jc_entry_var(0)) : jc_entry_exp(0);
  int ty;
  uint64_t bits;
  *env = 0;
  for (int i = jx_n; i-- > 1; )
    if (jx[i].kind != JX_COPY && !(jx[i].kind == JX_DATA && jc_literal(jx[i].orig, &ty, &bits)))
      *env = jc_bind_ref(*env, jc_entry_var(i), jx[i].orig);
  return defs;
}

/*****************************************************************************/
/* Decompiling combinators to lambda expressions, as Mhs.Reflect.decompile:
 * a combinator is reduced symbolically, after giving it the arguments it
 * lacks, which become the parameters of a lambda.  Constructors and the case
 * combinators become constructors and case expressions; the number of fields
 * of each arm comes from the arities in the case combinator. */

static int jc_nfresh;           /* the number of the next fresh variable */

static int
jc_fresh(int k)
{
  int v = JC_MKVAR(JV_X, jc_nfresh);
  jc_nfresh += k;
  return v;                     /* and the k-1 after it */
}

/* The number of arguments of a combinator that has a reduction rule, or 0. */
static int
jc_comb_arity(enum node_tag t)
{
  switch (t) {
  case T_I:                                         return 1;
  case T_K: case T_A: case T_U:                     return 2;
  case T_S: case T_B: case T_C: case T_Z: case T_K2:
  case T_P: case T_R:
  case T_IO_BIND: case T_IO_THEN: case T_IO_RETURN: return 3;
  case T_SS: case T_BB: case T_CC: case T_CCB:
  case T_O:                                         return 4;
  default:                                          return 0;
  }
}

/* The reduction rule of the combinator, applied to its arguments. */
static struct jc_exp *
jc_rule(enum node_tag t, struct jc_exp **as)
{
#define AP jc_app
  struct jc_exp *x = as[0], *y = as[1], *z = as[2], *w = as[3];
  switch (t) {
  case T_S:   return AP(AP(x, z), AP(y, z));
  case T_K:   return x;
  case T_I:   return x;
  case T_B:   return AP(x, AP(y, z));
  case T_C:   return AP(AP(x, z), y);
  case T_SS:  return AP(AP(x, AP(y, w)), AP(z, w));
  case T_BB:  return AP(AP(x, y), AP(z, w));
  case T_CC:  return AP(AP(x, AP(y, w)), z);
  case T_CCB: return AP(AP(x, z), AP(y, w));
  case T_A:   return y;
  case T_U:   return AP(y, x);
  case T_Z:   return AP(x, y);
  case T_K2:  return x;
  case T_P:   return AP(AP(z, x), y);
  case T_R:   return AP(AP(y, z), x);
  case T_O:   return AP(AP(w, x), y);
  case T_IO_BIND:   return AP(AP(x, z), y);
  case T_IO_RETURN: return AP(AP(z, x), y);
  case T_IO_THEN:   return AP(AP(x, z), AP(jc_leaf(mk_TAG(T_K)), y));
  default:    jc_fail("no rule");
  }
#undef AP
}

static bool
jc_is_atom(struct jc_exp *e)
{
  switch (e->kind) {
  case JE_VAR: case JE_LIT: case JE_PRIM: case JE_CON: case JE_FFI: case JE_TICK:
    return true;
  default:
    return false;
  }
}

static struct jc_exp *jc_dec(struct jc_exp *e);
static bool jc_has_fv(struct jc_exp *e, int var);

struct jc_fl_let {
  int var;
  struct jc_exp *rhs;
};

struct jc_fl_lets {
  struct jc_fl_let *items;
  int n, cap;
};

static void
jc_fl_push(struct jc_fl_lets *ls, int var, struct jc_exp *rhs)
{
  if (ls->n >= ls->cap) {
    int cap = ls->cap ? 2 * ls->cap : 8;
    struct jc_fl_let *ni = jc_alloc((size_t)cap * sizeof(struct jc_fl_let));
    if (ls->n)
      memcpy(ni, ls->items, (size_t)ls->n * sizeof(struct jc_fl_let));
    ls->items = ni;
    ls->cap = cap;
  }
  ls->items[ls->n++] = (struct jc_fl_let){ var, rhs };
}

static struct jc_exp *
jc_fl_wrap(struct jc_fl_lets *ls, struct jc_exp *body)
{
  for (int i = ls->n; i-- > 0; ) {
    if (jc_has_fv(body, ls->items[i].var))
      body = jc_let(JE_LET1, ls->items[i].var, ls->items[i].rhs, body);
  }
  return body;
}

/* Float non-PAP redexes out of a combinator expression e before it enters Y,
 * so thunks constructed outside a recursive loop keep the sharing they have
 * in the combinator graph (even when referenced only once syntactically
 * inside the loop, where bracket abstraction uses C/B/C' rather than S/S'). */
static struct jc_exp *
jc_float_redexes(struct jc_exp *e, struct jc_fl_lets *ls, bool bind_top)
{
  for (;;) {
    int n;
    struct jc_exp *h = jc_head(e, &n);
    enum node_tag t = h->kind == JE_PRIM ? jc_tag(h) : D_NONE;
    int ar = jc_comb_arity(t);
    if (ar > 0 && n >= ar) {
      struct jc_exp **as = jc_args(e, n, 0);
      jc_nred++;
      struct jc_exp *arg = as[ar - 1];
      if ((t == T_S || t == T_SS) && !jc_is_atom(arg)) {
        struct jc_exp *rhs = jc_dec(arg);
        if (jc_is_atom(rhs)) {
          as[ar - 1] = rhs;
        } else {
          int v = jc_fresh(1);
          jc_fl_push(ls, v, rhs);
          as[ar - 1] = jc_var(v);
        }
      }
      e = jc_apps(jc_rule(t, as), as + ar, n - ar);
      continue;
    }
    if (h->kind == JE_TICK && n >= 1) {
      struct jc_exp **as = jc_args(e, n, 0);
      e = jc_apps(as[0], as + 1, n - 1);
      continue;
    }
    if (n == 0)
      return e;
    bool is_pap = false;
    if (h->kind == JE_CON) {
      is_pap = true;
    } else if (h->kind == JE_PRIM) {
      int a = arity_virt(jc_eng, h->node);
      is_pap = (a < 0 || n < a);
    } else if (h->kind == JE_FFI) {
      is_pap = n < FFI_IX(GETVALUE(h->node)).ffi_arity;
    }
    if (is_pap || !bind_top) {
      struct jc_exp **as = jc_args(e, n, 0);
      for (int i = 0; i < n; i++)
        as[i] = jc_float_redexes(as[i], ls, true);
      return jc_apps(h, as, n);
    }
    struct jc_exp *rhs = jc_dec(e);
    if (jc_is_atom(rhs))
      return rhs;
    if (rhs->kind == JE_LAM)
      return e;
    int v = jc_fresh(1);
    jc_fl_push(ls, v, rhs);
    return jc_var(v);
  }
}

/* An arm of a case, for constructor k with n fields: f applied to the fields. */
static void
jc_dec_arm(struct jc_arm *arm, int k, int n, struct jc_exp *f)
{
  int v = jc_fresh(n);
  arm->k = k;
  arm->n = n;
  arm->vars = jc_alloc((size_t)(n + 1) * sizeof(int));
  for (int i = 0; i < n; i++)
    arm->vars[i] = v + i;
  arm->rhs = jc_dec(jc_app_vars(f, arm->vars, n));
}

static struct jc_exp *
jc_dec(struct jc_exp *e)
{
  for (;;) {
    int n;
    struct jc_exp *h = jc_head(e, &n);
    enum node_tag t = h->kind == JE_PRIM ? jc_tag(h) : D_NONE; /* D_NONE: not a combinator */
    int ar = jc_comb_arity(t);
    struct jc_exp **as = jc_args(e, n, ar);

    if (ar > 0 && n >= ar) {
      /* Reduce the combinator. */
      jc_nred++;
      struct jc_exp *arg = as[ar - 1];
      if ((t == T_S || t == T_SS) && !jc_is_atom(arg)) {
        /* The rule uses its last argument twice, so bind it to a variable. */
        struct jc_exp *rhs = jc_dec(arg);
        int v = jc_fresh(1);
        as[ar - 1] = jc_var(v);
        return jc_let(JE_LET1, v, rhs, jc_dec(jc_apps(jc_rule(t, as), as + ar, n - ar)));
      }
      e = jc_apps(jc_rule(t, as), as + ar, n - ar);
      continue;
    }
    if (ar > 0) {
      /* Too few arguments, so eta expand. */
      jc_nred++;
      int k = ar - n;
      int v = jc_fresh(k);
      int *vs = jc_alloc((size_t)k * sizeof(int));
      for (int i = 0; i < k; i++) {
        vs[i] = v + i;
        as[n + i] = jc_var(v + i);
      }
      return jc_lams(vs, k, jc_dec(jc_rule(t, as)));
    }
    if (t == T_Y && n >= 1) {
      /* Y f = let r = f r in r.  Float redexes out of f so they stay shared across r. */
      struct jc_fl_lets ls = { 0, 0, 0 };
      struct jc_exp *f = jc_float_redexes(as[0], &ls, false);
      int v = jc_fresh(1);
      struct jc_exp *r = jc_let(JE_LETREC, v, jc_dec(jc_app(f, jc_var(v))), 0);
      for (int i = 1; i < n; i++)
        r = jc_app(r, jc_dec(as[i]));
      return jc_fl_wrap(&ls, r);
    }
    if (h->kind == JE_TICK && n >= 1) {
      e = jc_apps(as[0], as + 1, n - 1);
      continue;
    }
    if (t == V_CASED || t == V_CASES) {
      /* D_a0_..._a{m-1} f0 ... f{m-1} e, and E_k1_n1_..._km_nm d f1 ... fm e */
      struct case_arity *ca = get_case_arity(jc_eng, h->node);
      int m = ca->m;
      int first = t == V_CASES; /* the first arm */
      int need = first + m + 1;
      if (n < need) {
        /* The scrutinee (and maybe arms) are missing, so eta expand. */
        int k = need - n;
        int v = jc_fresh(k);
        int *vs = jc_alloc((size_t)k * sizeof(int));
        for (int i = 0; i < k; i++)
          vs[i] = v + i;
        return jc_lams(vs, k, jc_dec(jc_app_vars(e, vs, k)));
      }
      struct jc_exp *c = jc_exp(JE_CASE);
      c->node = h->node;
      c->narms = m;
      c->arms = jc_alloc((size_t)(m + 1) * sizeof(struct jc_arm));
      for (int j = 0; j < m; j++)
        jc_dec_arm(&c->arms[j], first ? ca->tags[j] : j, ca->arities[j], as[first + j]);
      if (first)
        c->b = jc_dec(as[0]);
      c->a = jc_dec(as[first + m]);
      for (int i = need; i < n; i++)
        c = jc_app(c, jc_dec(as[i]));
      return c;
    }
    /* Anything else applied to arguments. */
    if (n == 0)
      return h;
    if (n == 1) {
      struct jc_exp *a = jc_dec(as[0]);
      if (h->kind == JE_PRIM) {
        enum node_tag f = jc_tag(h);
        while (a->kind == JE_APP && a->a->kind == JE_PRIM) {
          enum node_tag c = compose_prim(f, jc_tag(a->a));
          if (c == D_NONE)
            break;
          if (c == T_I)
            return a->b;
          f = c;
          h = jc_leaf(mk_TAG(c));
          a = a->b;
        }
      }
      return jc_app(h, a);
    }
    for (int i = 0; i < n; i++)
      h = jc_app(h, jc_dec(as[i]));
    return h;
  }
}

/*****************************************************************************/
/* Printing an expression, for the listing.  A case, let, or lambda in tail
 * position, which is where the code generator has them, starts a new line. */

static void jc_pp(FILE *f, struct jc_exp *e, int prec);

static void
jc_pp_leaf(FILE *f, struct jc_exp *e)
{
  switch (e->kind) {
  case JE_VAR:
    fprintf(f, "%s", jc_varname(e->var));
    break;
  case JE_LIT:
    switch (e->ty) {
    case JT_INT:   fprintf(f, "%"PRId64, (int64_t)e->bits); break;
    case JT_INT64: fprintf(f, "%"PRId64"#64", (int64_t)e->bits); break;
    case JT_DBL: {
      double d;
      memcpy(&d, &e->bits, sizeof d);
      fprintf(f, "%.17g#d", d);
      break;
    }
    default: {
      uint32_t w = (uint32_t)e->bits;
      float d;
      memcpy(&d, &w, sizeof d);
      fprintf(f, "%.9g#f", (double)d);
      break;
    }
    }
    break;
  case JE_PRIM: {
    enum node_tag tag = jc_tag(e);
    switch (tag) {
    case V_CASED: {
      struct case_arity *c = get_case_arity(jc_eng, e->node);
      fprintf(f, "D");
      for (uint32_t k = 0; k < c->m; k++)
        fprintf(f, "_%u", (unsigned)c->arities[k]);
      break;
    }
    case V_CASES:
    case V_LOOKS: {
      struct case_arity *c = get_case_arity(jc_eng, e->node);
      fprintf(f, "%c", tag == V_CASES ? 'E' : 'M');
      for (uint32_t j = 0; j < c->m; j++)
        fprintf(f, "_%u_%u", (unsigned)c->tags[j], (unsigned)c->arities[j]);
      break;
    }
    case V_LOOKD:
      fprintf(f, "L_%u", (unsigned)get_CASE_size(e->node));
      break;
    default:
      fprintf(f, "%s", TAGNAME(tag) ? TAGNAME(tag) : "?");
      break;
    }
    break;
  }
  case JE_CON: {
    int k, n;
    get_CON_info(e->node, &k, &n);
    fprintf(f, "C_%d_%d", k, n);
    break;
  }
  case JE_FFI:
    fprintf(f, "^%s", FFI_IX(GETVALUE(e->node)).ffi_name);
    break;
  default:
    fprintf(f, "tick");
    break;
  }
}

/* On one line; prec is 1 for an argument. */
static void
jc_pp(FILE *f, struct jc_exp *e, int prec)
{
  bool paren = prec > 0 && !jc_is_atom(e);
  if (paren)
    fprintf(f, "(");
  switch (e->kind) {
  case JE_APP:
    jc_pp(f, e->a, e->a->kind == JE_APP ? 0 : 1);
    fprintf(f, " ");
    jc_pp(f, e->b, 1);
    break;
  case JE_LAM:
    fprintf(f, "\\");
    for (; e->kind == JE_LAM; e = e->a)
      fprintf(f, " %s", jc_varname(e->var));
    fprintf(f, " -> ");
    jc_pp(f, e, 0);
    break;
  case JE_CASE:
    fprintf(f, "case ");
    jc_pp(f, e->a, e->a->kind == JE_CASE || e->a->kind == JE_LET1);
    fprintf(f, " of {");
    for (int j = 0; j < e->narms; j++) {
      fprintf(f, "%s C_%d_%d", j ? ";" : "", e->arms[j].k, e->arms[j].n);
      for (int i = 0; i < e->arms[j].n; i++)
        fprintf(f, " %s", jc_varname(e->arms[j].vars[i]));
      fprintf(f, " -> ");
      jc_pp(f, e->arms[j].rhs, 0);
    }
    if (e->b) {
      fprintf(f, "%s _ -> ", e->narms ? ";" : "");
      jc_pp(f, e->b, 0);
    }
    fprintf(f, " }");
    break;
  case JE_LET1:
    fprintf(f, "let %s = ", jc_varname(e->var));
    jc_pp(f, e->a, 0);
    fprintf(f, " in ");
    jc_pp(f, e->b, 0);
    break;
  case JE_LETREC:
    fprintf(f, "let rec %s = ", jc_varname(e->var));
    jc_pp(f, e->a, 0);
    fprintf(f, " in %s", jc_varname(e->var));
    break;
  default:
    jc_pp_leaf(f, e);
    break;
  }
  if (paren)
    fprintf(f, ")");
}

/* In tail position, at the start of a line that is indented ind. */
static void
jc_pp_tail(FILE *f, struct jc_exp *e, int ind)
{
  fprintf(f, "%*s", ind, "");
  switch (e->kind) {
  case JE_LAM:
    fprintf(f, "\\");
    for (; e->kind == JE_LAM; e = e->a)
      fprintf(f, " %s", jc_varname(e->var));
    fprintf(f, " ->\n");
    jc_pp_tail(f, e, ind + 2);
    break;
  case JE_CASE:
    fprintf(f, "case ");
    jc_pp(f, e->a, e->a->kind == JE_CASE || e->a->kind == JE_LET1);
    fprintf(f, " of\n");
    for (int j = 0; j < e->narms; j++) {
      fprintf(f, "%*sC_%d_%d", ind + 2, "", e->arms[j].k, e->arms[j].n);
      for (int i = 0; i < e->arms[j].n; i++)
        fprintf(f, " %s", jc_varname(e->arms[j].vars[i]));
      fprintf(f, " ->\n");
      jc_pp_tail(f, e->arms[j].rhs, ind + 4);
    }
    if (e->b) {
      fprintf(f, "%*s_ ->\n", ind + 2, "");
      jc_pp_tail(f, e->b, ind + 4);
    }
    break;
  case JE_LET1:
    fprintf(f, "let %s = ", jc_varname(e->var));
    jc_pp(f, e->a, 0);
    fprintf(f, " in\n");
    jc_pp_tail(f, e->b, ind);
    break;
  case JE_LETREC:
    fprintf(f, "let rec %s =\n", jc_varname(e->var));
    jc_pp_tail(f, e->a, ind + 2);
    fprintf(f, "%*sin %s\n", ind, "", jc_varname(e->var));
    break;
  default:
    jc_pp(f, e, 0);
    fprintf(f, "\n");
    break;
  }
}

/*****************************************************************************/
/* The primitives that the code generator computes itself, on unboxed values. */

enum {
  JP_NONE,
  JP_ARITH2,                    /* R0 := T0 op R0, which cannot fail; code is the instruction */
  JP_DIV,                       /* R0 := T0 op R0, or an exception; code is which */
  JP_ARITH1,                    /* R0 := op R0, also the conversions; code is which */
  JP_CMP,                       /* a comparison; code is the condition after comparing the operands */
  JP_ORD                        /* a 3-way Ordering comparison; code is LT cond, code2 is GT cond */
};
/* Division: quot and rem raise an exception when dividing by 0, and the
 * signed quot also when the result overflows (minBound by -1).
 * So they are only computed when the value is needed (see jc_strict_safe). */
enum { JD_SQUOT, JD_SREM, JD_UQUOT, JD_UREM };
/* The unary ones.  Most cannot fail; JU_TO_INT matches double_to_int64_exact
 * (wraps out-of-range finite values mod 2^64 and raises Overflow on NaN/Inf),
 * so it is excluded from jc_strict_safe. */
enum {
  JU_INT,                       /* code2 is the instruction */
  JU_FP1,                       /* code2 is the unary FP instruction */
  JU_FROM_SIGNED, JU_FROM_UNSIGNED, /* to floating point */
  JU_TO_INT,                    /* from floating point, of type ty2 (may raise Overflow) */
  JU_FP_TO_FP,                  /* from type ty2 */
  JU_CAST,                      /* the same bits, as another type */
  JU_FROM_FLT                   /* the bits of a Float; the upper half of a Float is undefined */
};

struct jc_prim {
  uint8_t cls;
  uint8_t ty;                   /* the type of the result; for JP_CMP of the operands */
  uint8_t code;
  uint8_t code2;
  uint8_t ty2;
};

static struct jc_prim
jc_prim(enum node_tag t)
{
#define P(...) return (struct jc_prim){ __VA_ARGS__ }
  switch (t) {
  case T_ADD:    case T_UADD:    P(JP_ARITH2, JT_INT, JI_ADD);
  case T_SUB:    case T_USUB:    P(JP_ARITH2, JT_INT, JI_SUB);
  case T_MUL:    case T_UMUL:    P(JP_ARITH2, JT_INT, JI_MUL);
  case T_AND:                    P(JP_ARITH2, JT_INT, JI_AND);
  case T_OR:                     P(JP_ARITH2, JT_INT, JI_OR);
  case T_XOR:                    P(JP_ARITH2, JT_INT, JI_XOR);
  case T_SHL:                    P(JP_ARITH2, JT_INT, JI_SHL);
  case T_SHR:                    P(JP_ARITH2, JT_INT, JI_SHR);
  case T_ASHR:                   P(JP_ARITH2, JT_INT, JI_SAR);
  case T_ADD64:  case T_UADD64:  P(JP_ARITH2, JT_INT64, JI_ADD);
  case T_SUB64:  case T_USUB64:  P(JP_ARITH2, JT_INT64, JI_SUB);
  case T_MUL64:  case T_UMUL64:  P(JP_ARITH2, JT_INT64, JI_MUL);
  case T_AND64:                  P(JP_ARITH2, JT_INT64, JI_AND);
  case T_OR64:                   P(JP_ARITH2, JT_INT64, JI_OR);
  case T_XOR64:                  P(JP_ARITH2, JT_INT64, JI_XOR);
  case T_SHL64:                  P(JP_ARITH2, JT_INT64, JI_SHL); /* the shift count is an Int */
  case T_SHR64:                  P(JP_ARITH2, JT_INT64, JI_SHR);
  case T_ASHR64:                 P(JP_ARITH2, JT_INT64, JI_SAR);
  case T_DADD:                   P(JP_ARITH2, JT_DBL, JI_FADD);
  case T_DSUB:                   P(JP_ARITH2, JT_DBL, JI_FSUB);
  case T_DMUL:                   P(JP_ARITH2, JT_DBL, JI_FMUL);
  case T_DDIV:                   P(JP_ARITH2, JT_DBL, JI_FDIV);
  case T_FADD:                   P(JP_ARITH2, JT_FLT, JI_FADD);
  case T_FSUB:                   P(JP_ARITH2, JT_FLT, JI_FSUB);
  case T_FMUL:                   P(JP_ARITH2, JT_FLT, JI_FMUL);
  case T_FDIV:                   P(JP_ARITH2, JT_FLT, JI_FDIV);

  case T_QUOT:                   P(JP_DIV, JT_INT, JD_SQUOT);
  case T_REM:                    P(JP_DIV, JT_INT, JD_SREM);
  case T_UQUOT:                  P(JP_DIV, JT_INT, JD_UQUOT);
  case T_UREM:                   P(JP_DIV, JT_INT, JD_UREM);
  case T_QUOT64:                 P(JP_DIV, JT_INT64, JD_SQUOT);
  case T_REM64:                  P(JP_DIV, JT_INT64, JD_SREM);
  case T_UQUOT64:                P(JP_DIV, JT_INT64, JD_UQUOT);
  case T_UREM64:                 P(JP_DIV, JT_INT64, JD_UREM);

  case T_NEG:    case T_UNEG:    P(JP_ARITH1, JT_INT, JU_INT, JI_NEG);
  case T_INV:                    P(JP_ARITH1, JT_INT, JU_INT, JI_NOT);
  case T_POPCOUNT:               P(JP_ARITH1, JT_INT, JU_INT, JI_POPCNT);
  case T_CLZ:                    P(JP_ARITH1, JT_INT, JU_INT, JI_CLZ);
  case T_CTZ:                    P(JP_ARITH1, JT_INT, JU_INT, JI_CTZ);
  case T_NEG64:  case T_UNEG64:  P(JP_ARITH1, JT_INT64, JU_INT, JI_NEG);
  case T_INV64:                  P(JP_ARITH1, JT_INT64, JU_INT, JI_NOT);
  case T_POPCOUNT64:             P(JP_ARITH1, JT_INT, JU_INT, JI_POPCNT);
  case T_CLZ64:                  P(JP_ARITH1, JT_INT, JU_INT, JI_CLZ);
  case T_CTZ64:                  P(JP_ARITH1, JT_INT, JU_INT, JI_CTZ);
  case T_DNEG:                   P(JP_ARITH1, JT_DBL, JU_FP1, JI_FNEG);
  case T_FNEG:                   P(JP_ARITH1, JT_FLT, JU_FP1, JI_FNEG);
  case T_DTRUNC:                 P(JP_ARITH1, JT_DBL, JU_FP1, JI_FRINTZ);
  case T_DFLOOR:                 P(JP_ARITH1, JT_DBL, JU_FP1, JI_FRINTM);
  case T_DCEIL:                  P(JP_ARITH1, JT_DBL, JU_FP1, JI_FRINTP);
  case T_DRINT:                  P(JP_ARITH1, JT_DBL, JU_FP1, JI_FRINTN);
  case T_FTRUNC:                 P(JP_ARITH1, JT_FLT, JU_FP1, JI_FRINTZ);
  case T_FFLOOR:                 P(JP_ARITH1, JT_FLT, JU_FP1, JI_FRINTM);
  case T_FCEIL:                  P(JP_ARITH1, JT_FLT, JU_FP1, JI_FRINTP);
  case T_FRINT:                  P(JP_ARITH1, JT_FLT, JU_FP1, JI_FRINTN);
  case T_ITOD:   case T_I64TOD:  P(JP_ARITH1, JT_DBL, JU_FROM_SIGNED);
  case T_UTOD:   case T_U64TOD:  P(JP_ARITH1, JT_DBL, JU_FROM_UNSIGNED);
  case T_ITOF:   case T_I64TOF:  P(JP_ARITH1, JT_FLT, JU_FROM_SIGNED);
  case T_UTOF:   case T_U64TOF:  P(JP_ARITH1, JT_FLT, JU_FROM_UNSIGNED);
  case T_DTOI:                   P(JP_ARITH1, JT_INT, JU_TO_INT, 0, JT_DBL);
  case T_DTOI64:                 P(JP_ARITH1, JT_INT64, JU_TO_INT, 0, JT_DBL);
  case T_FTOI:                   P(JP_ARITH1, JT_INT, JU_TO_INT, 0, JT_FLT);
  case T_FTOI64:                 P(JP_ARITH1, JT_INT64, JU_TO_INT, 0, JT_FLT);
  case T_DTOF:                   P(JP_ARITH1, JT_FLT, JU_FP_TO_FP, 0, JT_DBL);
  case T_FTOD:                   P(JP_ARITH1, JT_DBL, JU_FP_TO_FP, 0, JT_FLT);
  case T_ITOI64: case T_UTOU64:  P(JP_ARITH1, JT_INT64, JU_CAST);
  case T_I64TOI: case T_U64TOU:  P(JP_ARITH1, JT_INT, JU_CAST);
  case T_TODBL:                  P(JP_ARITH1, JT_DBL, JU_CAST);   /* the raw bit casts */
  case T_FROMDBL:                P(JP_ARITH1, JT_INT64, JU_CAST);
  case T_TOFLT:                  P(JP_ARITH1, JT_FLT, JU_CAST);
  case T_FROMFLT:                P(JP_ARITH1, JT_INT, JU_FROM_FLT);

  case T_LT:                     P(JP_CMP, JT_INT, JC_LT);
  case T_LE:                     P(JP_CMP, JT_INT, JC_LE);
  case T_GT:                     P(JP_CMP, JT_INT, JC_GT);
  case T_GE:                     P(JP_CMP, JT_INT, JC_GE);
  case T_EQ:                     P(JP_CMP, JT_INT, JC_EQ);
  case T_NE:                     P(JP_CMP, JT_INT, JC_NE);
  case T_ULT:                    P(JP_CMP, JT_INT, JC_LO);
  case T_ULE:                    P(JP_CMP, JT_INT, JC_LS);
  case T_UGT:                    P(JP_CMP, JT_INT, JC_HI);
  case T_UGE:                    P(JP_CMP, JT_INT, JC_HS);
  case T_LT64:                   P(JP_CMP, JT_INT64, JC_LT);
  case T_LE64:                   P(JP_CMP, JT_INT64, JC_LE);
  case T_GT64:                   P(JP_CMP, JT_INT64, JC_GT);
  case T_GE64:                   P(JP_CMP, JT_INT64, JC_GE);
  case T_EQ64:                   P(JP_CMP, JT_INT64, JC_EQ);
  case T_NE64:                   P(JP_CMP, JT_INT64, JC_NE);
  case T_ULT64:                  P(JP_CMP, JT_INT64, JC_LO);
  case T_ULE64:                  P(JP_CMP, JT_INT64, JC_LS);
  case T_UGT64:                  P(JP_CMP, JT_INT64, JC_HI);
  case T_UGE64:                  P(JP_CMP, JT_INT64, JC_HS);
  case T_DLT:                    P(JP_CMP, JT_DBL, JC_FLT);
  case T_DLE:                    P(JP_CMP, JT_DBL, JC_FLE);
  case T_DGT:                    P(JP_CMP, JT_DBL, JC_FGT);
  case T_DGE:                    P(JP_CMP, JT_DBL, JC_FGE);
  case T_DEQ:                    P(JP_CMP, JT_DBL, JC_FEQ);
  case T_DNE:                    P(JP_CMP, JT_DBL, JC_FNE);
  case T_FLT:                    P(JP_CMP, JT_FLT, JC_FLT);
  case T_FLE:                    P(JP_CMP, JT_FLT, JC_FLE);
  case T_FGT:                    P(JP_CMP, JT_FLT, JC_FGT);
  case T_FGE:                    P(JP_CMP, JT_FLT, JC_FGE);
  case T_FEQ:                    P(JP_CMP, JT_FLT, JC_FEQ);
  case T_FNE:                    P(JP_CMP, JT_FLT, JC_FNE);
  case T_ICMP:                   P(JP_ORD, JT_INT, JC_LT, JC_GT);
  case T_UCMP:                   P(JP_ORD, JT_INT, JC_LO, JC_HI);
  case T_ICMP64:                 P(JP_ORD, JT_INT64, JC_LT, JC_GT);
  case T_UCMP64:                 P(JP_ORD, JT_INT64, JC_LO, JC_HI);
  default:                       P(JP_NONE);
  }
#undef P
}

/* All the binary arithmetic primitives. */
static INLINE bool
jc_is_arith2(struct jc_prim p)
{
  return p.cls == JP_ARITH2 || p.cls == JP_DIV;
}

/* The expected scalar type (enum jc_ty) of argument arg_idx (0 or 1) of prim op. */
static int
jc_prim_arg_ty(enum node_tag op, struct jc_prim p, int arg_idx)
{
  if (p.cls == JP_ARITH1) {
    switch (op) {
    case T_ITOD:   case T_UTOD:   case T_ITOF:   case T_UTOF:
    case T_ITOI64: case T_UTOU64: case T_TOFLT:
      return JT_INT;
    case T_I64TOD: case T_U64TOD: case T_I64TOF: case T_U64TOF:
    case T_I64TOI: case T_U64TOU: case T_TODBL:
    case T_POPCOUNT64: case T_CLZ64: case T_CTZ64:
      return JT_INT64;
    case T_DTOI:   case T_DTOI64: case T_DTOF:   case T_FROMDBL:
      return JT_DBL;
    case T_FTOI:   case T_FTOI64: case T_FTOD:   case T_FROMFLT:
      return JT_FLT;
    default:
      return p.ty;
    }
  }
  if (arg_idx == 1 && (op == T_SHL64 || op == T_SHR64 || op == T_ASHR64))
    return JT_INT;
  return p.ty;
}

/*****************************************************************************/
/* The blocks: what the code generator makes.  A block is an operation with
 * operands, which jc_expand turns into instructions. */

/* The runtime helpers, by their index in evala_jit_helpers. */
enum { JH_EVALA = 0, JH_TOP = 1, JH_RET = 2, JH_YIELD = 4, JH_ALLOC1_SLOW = 6, JH_JIT_YIELD = 7,
       JH_STACKERR = 8, JH_DIV0 = 9, JH_OVF = 10, JH_JIT_EVALA = 11, JH_JIT_YIELD_LOOP = 12 };
static const char *const jc_hname[] = {
  [JH_EVALA] = "L_evala", [JH_TOP] = "L_evala_top", [JH_RET] = "L_evala_ret",
  [JH_YIELD] = "L_evala_yield", [JH_ALLOC1_SLOW] = "L_alloc1_slow", [JH_JIT_YIELD] = "L_jit_yield",
  [JH_STACKERR] = "L_evala_stackerr", [JH_DIV0] = "L_evala_raise_div0", [JH_OVF] = "L_evala_raise_ovf",
  [JH_JIT_EVALA] = "L_jit_evala", [JH_JIT_YIELD_LOOP] = "L_jit_yield_loop",
};

/* A stack slot is given by its distance from the stack pointer, in entries.
 * A node on the stack that is an argument or a field is an application
 * whose argument it is. */
#define JC_BLOCKS \
  /* Control. */ \
  B(LABEL)                      /* the label l1 is here */ \
  B(JUMP)                       /* jump to l1 */ \
  B(DROP)                       /* pop a entries from the stack */ \
  B(BRANCH)                     /* jump to l1 if cond holds */ \
  B(TAIL_JUMP)                  /* jump to the runtime helper a */ \
  B(EVAL)                       /* R0 := R0 evaluated; for a constructor with fields or a partial */ \
                                /*   application it is the head, and the spine is pushed */ \
  B(EVAL_CONSTR)                /* inline WHNF V_CONSTR peek, falling back to l1 (EVAL_CONSTR_SLOW) */ \
  B(EVAL_CONSTR_SLOW)           /* restore R0/STK and call L_evala */ \
  /* The function. */ \
  B(CHECK_STACK)                /* jump to l1 unless there is room for a entries on the stack */ \
  B(CHECK_ARITY)                /* jump to l1 unless there are a arguments */ \
  B(PUSH_SELF_ENTRY)            /* push the function, R0 */ \
  B(SELF_LOOP_PROLOGUE)         /* replace the spine of a arguments by the redex, the function, and the arguments */ \
  B(SLICE_CHECK)                /* count down the time slice; jump to l1 if it ran out */ \
  B(JIT_YIELD)                  /* the time slice ran out */ \
  B(UNDERFLOW_RET)              /* there are too few arguments */ \
  B(STACK_OVERFLOW) \
  B(FORWARD)                    /* R0 := reference 0 of the function R1; the code of a stub */ \
  /* Leaves, to a register. */ \
  B(LOAD_DIRECT)                /* reg := slot a */ \
  B(LOAD_SLOT)                  /* reg := the argument of slot a, a field */ \
  B(LOAD_ARG)                   /* reg := the argument of slot a, parameter b */ \
  B(LOAD_REF)                   /* reg := reference b of the function, which is in slot a */ \
  B(LOAD_CON)                   /* reg := the constructor imm */ \
  B(LOAD_PRIM)                  /* reg := the primitive imm */ \
  /* Building the graph of an expression on the stack, a cell at a time. */ \
  B(PUSH)                       /* push reg */ \
  B(POP)                        /* pop reg */ \
  B(PUSH_CON)                   /* push the constructor imm */ \
  B(PUSH_PRIM)                  /* push the primitive imm */ \
  B(MKAP)                       /* pop an argument and a function, push their application; l1 l2 as BOX */ \
  B(MKCOMPACT2)                 /* pop e1 and e0, push compact C_a_2; l1 l2 as BOX */ \
  B(BOX)                        /* push a new value node of type ty for the unboxed value R0; */ \
                                /*   the slow path of the allocation is at l1, and comes back to l2 */ \
  B(ALLOC1_SLOW)                /* R1 := a new cell, when the run of free cells is used up */ \
  /* Building the graph of an expression in a block of cells. */ \
  B(ALLOC_BLOCK)                /* jump to l1 unless the run of free cells has a cells */ \
  B(SLOW_BLOCK)                 /* build the a cells one at a time instead */ \
  B(CELL_ADDR)                  /* reg := cell a of the block */ \
  B(STORE_AP)                   /* cell a of the block := the application of T0 to T1 */ \
  B(STORE_COMPACT2)             /* cell a of the block := compact C_b_2 of T0 and T1 */ \
  B(STORE_VALUE)                /* cell a of the block := a value node of type ty for the unboxed value R0 */ \
  B(TAKE_BLOCK)                 /* R0 := the block, of a cells, which is now used */ \
  B(BUMP)                       /* the block, of a cells, is now used */ \
  /* Unboxed values, in R0 (or reg for IMM / UNBOX_EVALED_*). */ \
  B(IMM)                        /* reg := imm, of type ty */ \
  B(UNBOX_EVALED_ARG)           /* reg := the unboxed value of parameter b, in slot a, which is evaluated */ \
  B(EVAL_UNBOX_ARG)             /* ditto, fast-path if already value of type ty, else evaluate and update */ \
  B(UNBOX_EVALED_SLOT)          /* the same for a field */ \
  B(EVAL_UNBOX_SLOT) \
  B(UNBOX_EVALED_DIRECT)        /* reg := the unboxed value of slot a, which is evaluated */ \
  B(EVAL_UNBOX_DIRECT)          /* ditto, fast-path if already value of type ty, else evaluate and update */ \
  B(EVAL_UNBOX_R0)              /* R0 := the unboxed value of R0 (fast-path if already value of type ty) */ \
  B(EVAL_UNBOX)                 /* R0 := the unboxed value of R0, after evaluating it */ \
  B(SAVE)                       /* save R0, the first operand (on C stack if reg == R0, else reg) */ \
  B(ARITH2_IMM)                 /* R0 := R0 op imm, for the primitive a */ \
  B(ARITH2)                     /* R0 := lhs op rhs, for the primitive a; division uses l1 l2 l3 */ \
  B(ARITH1)                     /* R0 := op R0, for the primitive a; JU_TO_INT uses l1 l2 */ \
  B(TO_INT_SLOW)                /* cold stub for JU_TO_INT out-of-range/NaN/Inf; l1=ovf, l2=done */ \
  B(CCALL)                      /* R0 := direct C call to ffi_entry imm; RNF abort stub at l1 */ \
  B(RNF_ABORT)                  /* cold stub: enter T_IO_PERFORMIO via L_jit_evala to trigger rnf_abort */ \
  B(ARR_READ)                   /* R0=ioarray*, reg/cstack=idx; (bounds-check -> l1 if WANT_BOUNDSCHECK); push array[idx] */ \
  B(ARR_WRITE)                  /* R0=ioarray*, reg/cstack=idx, stk[0]=val; pop val, (bounds-check -> l1); array[idx]:=val */ \
  B(BS_READ)                    /* R0=forptr*, reg/cstack=idx, a=kind; (bounds-check -> l1); R0 := unboxed elem[idx] */ \
  B(BS_WRITE)                   /* R0=forptr*, reg/cstack=idx, cstack=val, a=kind; (bounds-check -> l1); elem[idx]:=val */ \
  B(PIO_ARR_READ)               /* R0=ioarray*, reg/cstack=idx; CHECK_RNF -> l2; (bounds-check -> l1); R0 := array[idx] */ \
  B(PIO_BS_READ)                /* R0=forptr*, reg/cstack=idx, a=kind; CHECK_RNF -> l2; (bounds-check -> l1); R0 := elem[idx] */ \
  B(DIVIDE_BY_ZERO) \
  B(OVERFLOW) \
  B(CMP_OP)                     /* compare with the primitive a: */ \
  B(CMP_IMM)                    /*   compare R0 and imm */ \
  B(CMP)                        /*   compare the saved operand and R0, of type ty */ \
  /* Evaluating for seq. */ \
  B(SEQ_DIRECT)                 /* evaluate slot a, and update it; uses l1 */ \
  B(SEQ_ARG)                    /* evaluate an expression: */ \
  B(SEQ_EVAL)                   /*   evaluate R0, and drop the spine */ \
  /* Case. */ \
  B(CASE_SCRUT)                 /* the scrutinee: */ \
  B(CASE_TAG)                   /*   T2 := the constructor number of R0 */ \
  B(CASE_TAG_COMPACT)           /*   T2 := constructor number of R0 (compact or V_CONSTR); T3 := stack fields if b */ \
  B(CASE_NFIELDS)               /*   T3 := the number of fields of R0 */ \
  B(CASE_MATCH)                 /* jump to l1 if T2 is a */ \
  B(BRANCH_COMPACT)             /* jump to l1 if R0 is a compact C_k_2 (bit 1 == 0) */ \
  B(UNPACK_COMPACT2)            /* push e1 and e0 of compact C_a_2 in R0 */ \
  B(CASE_DEFAULT)               /* the default: pop the fields */ \
  B(ARM)                        /* the arm for constructor a with b fields, vars */ \
  B(ARM_BOOL)                   /* the arm for False (a is 0) or True (1) of a comparison */ \
  B(ARM_ORD)                    /* the arm for LT (a is 0), EQ (1), or GT (2) of a 3-way comparison */ \
  /* Let. */ \
  B(LET1)                       /* bind var, to what is pushed next */ \
  B(LET1_STRICT)                /* ditto, to a value of type ty */ \
  /* Returning. */ \
  B(POP_PAIR)                   /* pop T1 and T0, an argument and a function */ \
  B(OVERWRITE_REDEX)            /* pop a entries; the redex, which is then on top, := the application of T0 to T1; */ \
                                /*   R0 := T0, to evaluate next */ \
  B(SETIND_REDEX)               /* the redex := an indirection to R0; pop a entries, also the redex */ \
  B(RETURN_VALUE)               /* the redex := a value node of type ty for the unboxed value R0; */ \
                                /*   R0 := the redex; pop a entries, also the redex */ \
  B(RETURN_COMPACT2)            /* the redex := compact C_b_2(T0, T1); R0 := redex; pop a entries incl redex */ \
  B(RETURN_CON)                 /* push a-1 contiguous spine cells from R0, and R0 := constructor imm */ \
  B(TAIL_JIT)                   /* push a-1 spine cells, R0 := D_JIT imm, slice check -> l1, jump to code */ \
  B(PUSH_SPINE)                 /* push a-1 contiguous spine cells from R0, R0 := prim imm (if b) else T3 */ \
  B(SELF_TAIL_CALL)             /* a tail call of the function itself: */ \
  B(MOVE_ARGS)                  /*   move the a new arguments, which are on top of b entries, to the parameters */

enum jc_bop {
#define B(name) JB_##name,
  JC_BLOCKS
#undef B
  JB_NUM
};
static const char *const jc_bname[] = {
#define B(name) #name,
  JC_BLOCKS
#undef B
};

struct jc_block {
  struct jc_block *next;
  uint8_t          op;          /* enum jc_bop */
  uint8_t          reg;         /* enum jc_reg */
  uint8_t          ty;          /* enum jc_ty */
  uint8_t          cond;        /* enum jc_cond */
  int              a, b;
  int              l1, l2, l3;  /* labels */
  uint64_t         imm;
  int              var;         /* a variable, for the listing */
  const int       *vars;
  int              first;       /* its first instruction */
};

struct jc_blist { struct jc_block *head, *tail; };

/* Pending call-site metadata recorded during jc_expand before ja_assemble assigns offsets. */
struct jc_site_rec {
  int      resume_insn;
  int      ret_insn;
  uint16_t depth;
  uint8_t  cpush;
  uint8_t  flags;
};

/* The state of the code generator, for a function. */
static struct {
  int             next_lbl;     /* the number of the next label */
  NODEPTR        *refs;         /* the references to the graph, see LOAD_REF */
  int             nrefs, maxrefs;
  struct jc_blist code;         /* the blocks */
  struct jc_blist stubs;        /* the blocks of the slow paths, which follow the code */
  int             self_slot;    /* the slot with the function, counted from the first slot */
  int             max_push;     /* the most entries pushed below the stack pointer at entry */
  int             depth_base;   /* entries below the entry stack pointer = depth + depth_base */
  int             yield_lbl;    /* shared L_evala_yield stub for TAIL_JIT, or -1 */
  int             r0_var;       /* variable whose unboxed value is currently live in JR_R0, or JC_NOVAR */
  int             cpush;        /* current number of JB_SAVE unboxed words on C stack */
  bool            self_loop;    /* true if compiling a self-loop */
  struct jc_site_rec *sites;    /* call sites for on-demand resched() checkpointing */
  int             nsites, maxsites;
} jc_cg;

static void
jc_add_site(int resume_insn, int ret_insn, int depth, int cpush, int flags)
{
  if (cpush < 0 || cpush > UINT8_MAX)
    jc_fail("too many saved values");
  if (depth < 0 || depth > UINT16_MAX)
    jc_fail("stack too deep");
  if (jc_cg.nsites >= jc_cg.maxsites) {
    int max = jc_cg.maxsites ? 2 * jc_cg.maxsites : 8;
    struct jc_site_rec *ss = jc_alloc((size_t)max * sizeof(struct jc_site_rec));
    if (jc_cg.nsites)
      memcpy(ss, jc_cg.sites, (size_t)jc_cg.nsites * sizeof(struct jc_site_rec));
    jc_cg.sites = ss;
    jc_cg.maxsites = max;
  }
  jc_cg.sites[jc_cg.nsites++] = (struct jc_site_rec){
    .resume_insn = resume_insn,
    .ret_insn    = ret_insn,
    .depth       = (uint16_t)depth,
    .cpush       = (uint8_t)cpush,
    .flags       = (uint8_t)(flags | (jc_cg.self_loop ? JSF_SELF_LOOP : 0)),
  };
}

static int
jc_fresh_lbl(void)
{
  return jc_cg.next_lbl++;
}

static struct jc_block *
jc_emit_to(struct jc_blist *l, int op)
{
  struct jc_block *b = jc_alloc(sizeof(struct jc_block));
  b->op = (uint8_t)op;
  b->var = JC_NOVAR;
  if (l->tail)
    l->tail->next = b;
  else
    l->head = b;
  l->tail = b;
  return b;
}

/* True if emitting block (op, reg) into the current straight-line stream is
 * guaranteed not to modify JR_R0 (conservative whitelist; labels and unknown
 * blocks invalidate jc_cg.r0_var). */
static bool
jc_block_preserves_r0(int op, int reg)
{
  switch (op) {
  case JB_ARM_BOOL: case JB_ARM_ORD: case JB_ARM: case JB_CMP_OP: case JB_LET1_STRICT:
  case JB_LET1: case JB_SELF_TAIL_CALL: case JB_CASE_SCRUT: case JB_SEQ_ARG:
  case JB_CMP_IMM: case JB_CMP: case JB_BRANCH: case JB_SAVE: case JB_DROP:
  case JB_ALLOC_BLOCK: case JB_STORE_AP: case JB_STORE_COMPACT2: case JB_STORE_VALUE:
  case JB_PUSH: case JB_PUSH_CON: case JB_PUSH_PRIM: case JB_BUMP:
  case JB_BOX:
    return true;
  case JB_LOAD_DIRECT: case JB_LOAD_SLOT: case JB_LOAD_ARG: case JB_LOAD_REF:
  case JB_LOAD_CON: case JB_LOAD_PRIM: case JB_CELL_ADDR: case JB_IMM:
  case JB_UNBOX_EVALED_ARG: case JB_UNBOX_EVALED_SLOT: case JB_UNBOX_EVALED_DIRECT:
    return reg != JR_R0;
  default:
    return false;
  }
}

static struct jc_block *
jc_emit_code(int op, int reg)
{
  if (!jc_block_preserves_r0(op, reg))
    jc_cg.r0_var = JC_NOVAR;
  struct jc_block *b = jc_emit_to(&jc_cg.code, op);
  b->reg = (uint8_t)reg;
  return b;
}

static struct jc_block *
jc_emit(int op)
{
  return jc_emit_code(op, JR_R0);
}

static struct jc_block *
jc_emit_a(int op, int a)
{
  struct jc_block *b = jc_emit(op);
  b->a = a;
  return b;
}

static struct jc_block *
jc_emit_r(int op, int reg)
{
  return jc_emit_code(op, reg);
}

static void
jc_emit_l(int op, int l)
{
  jc_emit(op)->l1 = l;
}

static void
jc_stub_l(int op, int l)
{
  jc_emit_to(&jc_cg.stubs, op)->l1 = l;
}

static int
jc_yield_lbl(void)
{
  if (jc_cg.yield_lbl < 0) {
    jc_cg.yield_lbl = jc_fresh_lbl();
    jc_stub_l(JB_LABEL, jc_cg.yield_lbl);
    jc_emit_to(&jc_cg.stubs, JB_TAIL_JUMP)->a = JH_YIELD;
  }
  return jc_cg.yield_lbl;
}

static void
jc_append(struct jc_blist *l, struct jc_blist m)
{
  if (!m.head)
    return;
  if (l->tail)
    l->tail->next = m.head;
  else
    l->head = m.head;
  l->tail = m.tail;
}

/* Record that the stack holds depth slots (in the depth numbering of the code generator).
 * The function prologue checks that there is room for the deepest one. */
static void
jc_note_depth(int depth)
{
  if (depth + jc_cg.depth_base > jc_cg.max_push)
    jc_cg.max_push = depth + jc_cg.depth_base;
}

static int
jc_add_ref(NODEPTR v)
{
  for (int i = 0; i < jc_cg.nrefs; i++)
    if (jc_cg.refs[i].node_bits == v.node_bits)
      return i;
  if (jc_cg.nrefs >= jc_cg.maxrefs) {
    int max = jc_cg.maxrefs ? 2 * jc_cg.maxrefs : 16;
    NODEPTR *refs = jc_alloc((size_t)max * sizeof(NODEPTR));
    if (jc_cg.nrefs)
      memcpy(refs, jc_cg.refs, (size_t)jc_cg.nrefs * sizeof(NODEPTR));
    jc_cg.refs = refs;
    jc_cg.maxrefs = max;
  }
  jc_cg.refs[jc_cg.nrefs] = v;
  return jc_cg.nrefs++;
}

/*****************************************************************************/
/* The environment.
 * The code generator counts the stack slots of a function from 0, and depth
 * is their number at a point in the code, so slot s is depth - 1 - s entries
 * from the stack pointer.
 *   JN_PARAM   parameter ix: the argument of the application that is ix
 *              entries above slot 0, i.e., of the spine
 *   JN_SLOT    a field of a constructor: the argument of the application in slot ix
 *   JN_DIRECT  the node in slot ix: the function itself, a let, or a parameter of a self loop
 *   JN_REF     a node of the graph, or another compiled function
 */

static struct jc_env *
jc_bind(struct jc_env *env, int v, int kind, int ix, bool ev)
{
  struct jc_env *e = jc_alloc(sizeof(struct jc_env));
  e->next = env;
  e->var = v;
  e->kind = (uint8_t)kind;
  e->ix = ix;
  e->ev = ev;
  return e;
}

static struct jc_env *
jc_bind_join(struct jc_env *env, int v, int depth, int lbl)
{
  struct jc_env *e = jc_bind(env, v, JN_JOIN, depth, false);
  e->lbl = lbl;
  return e;
}

static struct jc_env *
jc_lookup(struct jc_env *env, int v)
{
  for (; env; env = env->next)
    if (env->var == v)
      return env;
  return 0;
}

/* The variable is now known to be evaluated. */
static struct jc_env *
jc_mark_evaluated(int v, struct jc_env *env)
{
  struct jc_env *last = 0;
  for (struct jc_env *e = env; e; e = e->next)
    if (e->var == v && e->kind != JN_REF)
      last = e;
  if (!last)
    return env;
  /* Copy the environment up to the last entry for the variable. */
  struct jc_env *res = 0, **tailp = &res;
  for (struct jc_env *e = env; ; e = e->next) {
    struct jc_env *c = jc_alloc(sizeof(struct jc_env));
    *c = *e;
    if (c->var == v && c->kind != JN_REF)
      c->ev = true;
    *tailp = c;
    tailp = &c->next;
    if (e == last)
      break;
  }
  return res;
}

static bool
jc_is_evaluated(struct jc_env *env, int v)
{
  struct jc_env *e = jc_lookup(env, v);
  return e && e->kind != JN_REF && e->ev;
}

/*****************************************************************************/
/* What the code generator needs to know about an expression. */

/* Map a direct-FFI signature type character to its JIT scalar type, or -1 if unsupported. */
static int
jc_ffi_ty(char c)
{
  switch (c) {
  case 'd': return JT_DBL;
  case 'f': return JT_FLT;
  case 'i': case 'u': case 'I': return JT_INT;
  case 'L': return JT_INT64;
  case 'p': return JT_PTR;
  default:  return -1;
  }
}

/* Match IO.performIO (^f a_0 ... a_{n-1}) where ^f has a direct C signature
 * and function pointer supported by this JIT backend (all args in ABI regs). */
#define JC_MAX_CCALL_ARGS 16
static bool
jc_direct_ffi(struct jc_env *env, struct jc_exp *e, const struct ffi_entry **out_fe,
              struct jc_exp **out_args, int *out_n, int *out_ret_ty)
{
  enum node_tag op;
  struct jc_exp *inner;
  if (!jc_prim1(e, &op, &inner) || op != T_IO_PERFORMIO)
    return false;
  int n;
  struct jc_exp *h = jc_head(inner, &n);
  if (n > JC_MAX_CCALL_ARGS)
    return false;
  NODEPTR fnode;
  if (h->kind == JE_FFI) {
    fnode = h->node;
  } else if (env && h->kind == JE_VAR) {
    struct jc_env *ve = jc_lookup(env, h->var);
    if (!ve || ve->kind != JN_REF || is_VIRT(ve->ref) ||
        FUN(ve->ref).node_bits != MK_DATA_TAG(D_IO_CCALL))
      return false;
    fnode = ve->ref;
  } else {
    return false;
  }
  int ix = (int)GETVALUE(fnode);
  const struct ffi_entry *fe = ix < num_ffi ? &ffi_table[ix] : &xffi_table[ix - num_ffi];
  if (!fe->ffi_sig || !fe->ffi_cfunc || n != fe->ffi_arity)
    return false;
  const char *sig = fe->ffi_sig;
  int rty = jc_ffi_ty(sig[0]);
  if (rty < 0)
    return false;
  int ngpr = 0, nfp = 0;
  for (int i = 0; i < n; i++) {
    char c = sig[1 + i];
    if (!c || jc_ffi_ty(c) < 0)
      return false;
    if (c == 'd' || c == 'f')
      nfp++;
    else
      ngpr++;
  }
  if (sig[1 + n] != '\0')
    return false;
#if defined(__aarch64__)
  if (ngpr > 8 || nfp > 8)
    return false;
#else
  if (ngpr > 6 || nfp > 8)
    return false;
#endif
  if (out_fe)
    *out_fe = fe;
  if (out_args) {
    struct jc_exp *cur = inner;
    for (int i = n - 1; i >= 0; i--) {
      out_args[i] = cur->b;
      cur = cur->a;
    }
  }
  if (out_n)
    *out_n = n;
  if (out_ret_ty)
    *out_ret_ty = rty;
  return true;
}

static void
jc_bs_kind_info(int kind, int *shift, int *mem_imm, int *val_ty)
{
  _Static_assert(sizeof(value_t) == 8 && sizeof(void *) == 8 && sizeof(HsFunPtr) == 8,
                 "JIT BS.read/BS.write assumes 64-bit words and pointers");
  switch (kind) {
  case BSK_WORD8:  *shift = 0; *mem_imm =  1; *val_ty = JT_INT;    break;
  case BSK_WORD16: *shift = 1; *mem_imm =  2; *val_ty = JT_INT;    break;
  case BSK_WORD32: *shift = 2; *mem_imm =  4; *val_ty = JT_INT;    break;
  case BSK_INT8:   *shift = 0; *mem_imm = -1; *val_ty = JT_INT;    break;
  case BSK_INT16:  *shift = 1; *mem_imm = -2; *val_ty = JT_INT;    break;
  case BSK_INT32:  *shift = 2; *mem_imm = -4; *val_ty = JT_INT;    break;
  case BSK_WORD:   *shift = 3; *mem_imm =  8; *val_ty = JT_INT;    break;
  case BSK_INT64:  *shift = 3; *mem_imm =  8; *val_ty = JT_INT64;  break;
  case BSK_FLT32:  *shift = 2; *mem_imm =  4; *val_ty = JT_FLT;    break;
  case BSK_DBL:    *shift = 3; *mem_imm =  8; *val_ty = JT_DBL;    break;
  case BSK_PTR:    *shift = 3; *mem_imm =  8; *val_ty = JT_PTR;    break;
  case BSK_FUNPTR: *shift = 3; *mem_imm =  8; *val_ty = JT_FUNPTR; break;
  default:         *shift = 3; *mem_imm =  8; *val_ty = JT_INT;    break;
  }
}

static bool
jc_bs_kind_ok(int64_t kd)
{
  if (kd < 0 || kd > BSK_FUNPTR)
    return false;
#if !WANT_INT64
  if (kd == BSK_INT64) return false;
#endif
#if !WANT_FLOAT32
  if (kd == BSK_FLT32) return false;
#endif
#if !WANT_FLOAT64
  if (kd == BSK_DBL) return false;
#endif
  return true;
}

/* Match IO.performIO (A.read arr idx) or IO.performIO (BS.read kind bs idx). */
struct jc_pio_read {
  bool is_bs;
  int  bs_kind;
  int  val_ty;                  /* for is_bs: unboxed result type */
  struct jc_exp *arr;
  struct jc_exp *idx;
};

static bool
jc_match_pio_read(struct jc_exp *e, struct jc_pio_read *r)
{
  enum node_tag op;
  struct jc_exp *inner;
  if (!jc_prim1(e, &op, &inner) || op != T_IO_PERFORMIO)
    return false;
  int n;
  struct jc_exp *h = jc_head(inner, &n);
  if (h->kind != JE_PRIM)
    return false;
  enum node_tag t = jc_tag(h);
  if (t == T_ARR_READ && n == 2) {
    struct jc_exp **as = jc_args(inner, 2, 0);
    if (r) {
      r->is_bs   = false;
      r->bs_kind = 0;
      r->val_ty  = JT_INT;
      r->arr     = as[0];
      r->idx     = as[1];
    }
    return true;
  }
  if (t == T_BS_READ && n == 3) {
    struct jc_exp **as = jc_args(inner, 3, 0);
    if (as[0]->kind != JE_LIT || as[0]->ty != JT_INT || !jc_bs_kind_ok((int64_t)as[0]->bits))
      return false;
    if (r) {
      int shift, mem_imm;
      r->is_bs   = true;
      r->bs_kind = (int)as[0]->bits;
      jc_bs_kind_info(r->bs_kind, &shift, &mem_imm, &r->val_ty);
      r->arr     = as[1];
      r->idx     = as[2];
    }
    return true;
  }
  return false;
}

/* The type of an expression that jc_unboxed computes itself,
 * i.e., a literal, arithmetic, direct unsafe C call, or performIO (BS.read ...). */
static bool
jc_unboxed_ty(struct jc_env *env, struct jc_exp *e, int *ty)
{
  enum node_tag op;
  struct jc_exp *a, *b;
  struct jc_prim p;
  if (e->kind == JE_LIT) {
    *ty = e->ty;
    return true;
  }
  if (jc_prim2(e, &op, &a, &b) && jc_is_arith2(p = jc_prim(op))) {
    *ty = p.ty;
    return true;
  }
  if (jc_prim1(e, &op, &a) && (p = jc_prim(op)).cls == JP_ARITH1) {
    *ty = p.ty;
    return true;
  }
  if (jc_direct_ffi(env, e, 0, 0, 0, ty))
    return true;
  {
    struct jc_pio_read pr;
    if (jc_match_pio_read(e, &pr) && pr.is_bs) {
      *ty = pr.val_ty;
      return true;
    }
  }
  return false;
}

/* Strip integer identity operations (+ 0, - 0, * 1, | 0, ^ 0, & -1, shift 0,
 * quot/uquot 1) for Int and Int64.  Returns true if at least one identity op
 * was stripped, storing the inner expression and scalar type. */
static bool
jc_arith_identity(struct jc_exp *e, struct jc_exp **inner, int *ty)
{
  bool stripped = false;
  int last_ty = JT_INT;
  for (;;) {
    enum node_tag op;
    struct jc_exp *a, *b, *next = 0;
    if (!jc_prim2(e, &op, &a, &b))
      break;
    struct jc_prim p = jc_prim(op);
    if (p.ty != JT_INT && p.ty != JT_INT64)
      break;
    if (p.cls == JP_ARITH2) {
      switch (p.code) {
      case JI_ADD: case JI_OR: case JI_XOR:
        if (a->kind == JE_LIT && a->bits == 0)      next = b;
        else if (b->kind == JE_LIT && b->bits == 0) next = a;
        break;
      case JI_SUB: case JI_SHL: case JI_SHR: case JI_SAR:
        if (b->kind == JE_LIT && b->bits == 0)      next = a;
        break;
      case JI_MUL:
        if (a->kind == JE_LIT && a->bits == 1)      next = b;
        else if (b->kind == JE_LIT && b->bits == 1) next = a;
        break;
      case JI_AND:
        if (a->kind == JE_LIT && a->bits == ~(uint64_t)0)      next = b;
        else if (b->kind == JE_LIT && b->bits == ~(uint64_t)0) next = a;
        break;
      default:
        break;
      }
    } else if (p.cls == JP_DIV && (p.code == JD_SQUOT || p.code == JD_UQUOT)) {
      if (b->kind == JE_LIT && b->bits == 1)
        next = a;
    }
    if (!next)
      break;
    e = next;
    last_ty = p.ty;
    stripped = true;
  }
  if (stripped) {
    *inner = e;
    *ty = last_ty;
  }
  return stripped;
}

/* If e is an integer identity op on an already-boxed leaf (a literal or an
 * evaluated variable), return that leaf directly so lazy graph building reuses
 * the existing boxed node instead of unboxing and allocating a duplicate cell. */
static struct jc_exp *
jc_unwrap_boxed_id(struct jc_env *env, struct jc_exp *e)
{
  struct jc_exp *inner;
  int ty;
  if (jc_arith_identity(e, &inner, &ty) &&
      (inner->kind == JE_LIT || (inner->kind == JE_VAR && jc_is_evaluated(env, inner->var))))
    return inner;
  return e;
}

/* True if a JP_DIV primitive p with divisor b can never raise DivideByZero
 * or Overflow: b is a non-zero literal, and for signed quot, b != -1. */
static bool
jc_safe_div_rhs(struct jc_prim p, struct jc_exp *b)
{
  return b->kind == JE_LIT && b->bits != 0 &&
         (p.code != JD_SQUOT || b->bits != ~(uint64_t)0);
}

/* True if the unboxed value of the expression can be computed without
 * evaluating anything and without failing: a literal, an evaluated variable,
 * or safe arithmetic (including division by a non-failing constant divisor)
 * on such. */
static bool
jc_strict_safe(struct jc_env *env, struct jc_exp *e)
{
  enum node_tag op;
  struct jc_exp *a, *b;
  struct jc_prim p;
  if (e->kind == JE_LIT)
    return true;
  if (e->kind == JE_VAR)
    return jc_is_evaluated(env, e->var);
  if (jc_prim2(e, &op, &a, &b)) {
    p = jc_prim(op);
    if (p.cls == JP_ARITH2 || (p.cls == JP_DIV && jc_safe_div_rhs(p, b)))
      return jc_strict_safe(env, a) && jc_strict_safe(env, b);
  }
  if (jc_prim1(e, &op, &a)) {
    p = jc_prim(op);
    if (p.cls == JP_ARITH1 && p.code != JU_TO_INT)
      return jc_strict_safe(env, a);
  }
  return false;
}

/* Arithmetic that can be computed now, and stored as a value node instead of
 * building its application. */
static bool
jc_boxed_safe_arith(struct jc_env *env, struct jc_exp *e)
{
  enum node_tag op;
  struct jc_exp *a, *b;
  struct jc_prim p;
  if (jc_prim2(e, &op, &a, &b)) {
    p = jc_prim(op);
    return (p.cls == JP_ARITH2 || (p.cls == JP_DIV && jc_safe_div_rhs(p, b))) &&
           jc_strict_safe(env, a) && jc_strict_safe(env, b);
  }
  if (jc_prim1(e, &op, &a)) {
    p = jc_prim(op);
    return p.cls == JP_ARITH1 && p.code != JU_TO_INT && jc_strict_safe(env, a);
  }
  return false;
}

/* Conservative bottom-up strictness check: true if evaluating the expression
 * to WHNF is guaranteed to evaluate x to WHNF on every execution path. */
static bool
jc_strict_in(struct jc_env *env, int x, struct jc_exp *e)
{
  enum node_tag op;
  struct jc_exp *a, *b;
  struct jc_prim p;
  switch (e->kind) {
  case JE_VAR:
    return e->var == x;
  case JE_APP:
    if (jc_prim2(e, &op, &a, &b) &&
        (op == T_SEQ || jc_is_arith2(p = jc_prim(op)) || p.cls == JP_CMP || p.cls == JP_ORD))
      return jc_strict_in(env, x, a) || jc_strict_in(env, x, b);
    if (jc_prim1(e, &op, &a) && jc_prim(op).cls == JP_ARITH1)
      return jc_strict_in(env, x, a);
    {
      struct jc_exp *as[JC_MAX_CCALL_ARGS];
      int n;
      if (jc_direct_ffi(env, e, 0, as, &n, 0)) {
        for (int i = 0; i < n; i++)
          if (jc_strict_in(env, x, as[i]))
            return true;
        return false;
      }
    }
    {
      struct jc_pio_read pr;
      if (jc_match_pio_read(e, &pr))
        return jc_strict_in(env, x, pr.arr) || jc_strict_in(env, x, pr.idx);
    }
    return jc_strict_in(env, x, e->a);
  case JE_CASE:
    if (jc_strict_in(env, x, e->a))
      return true;
    if (e->narms == 0 && !e->b)
      return false;
    for (int j = 0; j < e->narms; j++) {
      for (int i = 0; i < e->arms[j].n; i++)
        if (e->arms[j].vars[i] == x)
          return false;
      if (!jc_strict_in(env, x, e->arms[j].rhs))
        return false;
    }
    return !e->b || jc_strict_in(env, x, e->b);
  case JE_LET1:
    return (x != e->var && jc_strict_in(env, x, e->b)) ||
           (jc_strict_in(env, x, e->a) && jc_strict_in(env, e->var, e->b));
  default:
    return false;
  }
}

/* The number of cells of the graph of an expression. */
static bool
jc_is_compact2(struct jc_exp *e, int *k, struct jc_exp **e0, struct jc_exp **e1)
{
  if (e->kind != JE_APP || e->a->kind != JE_APP || e->a->a->kind != JE_CON)
    return false;
  int ck, cn;
  get_CON_info(e->a->a->node, &ck, &cn);
  if (cn != 2 || ck > 1)
    return false;
  *k = ck;
  *e0 = e->a->b;
  *e1 = e->b;
  return true;
}

static int
jc_count_apps(struct jc_env *env, struct jc_exp *e)
{
  e = jc_unwrap_boxed_id(env, e);
  if (jc_boxed_safe_arith(env, e))
    return 1;
  int ck;
  struct jc_exp *c0, *c1;
  if (jc_is_compact2(e, &ck, &c0, &c1))
    return 1 + jc_count_apps(env, c0) + jc_count_apps(env, c1);
  if (e->kind == JE_APP)
    return 1 + jc_count_apps(env, e->a) + jc_count_apps(env, e->b);
  return 0;
}

static bool jc_has_fv(struct jc_exp *e, int var);
static bool jc_is_con_app(struct jc_exp *e, int *k, int *n, struct jc_exp ***args);
static bool jc_is_join_let(struct jc_exp *e);

/* True if e is already in WHNF (a literal, primitive, constructor, or
 * saturated constructor application). */
static bool
jc_is_whnf(struct jc_exp *e)
{
  int k, n;
  struct jc_exp **args;
  return e->kind == JE_LIT || e->kind == JE_PRIM || e->kind == JE_CON ||
         jc_is_con_app(e, &k, &n, &args);
}

/* Saturated CPS call to A.read (4 args: arr idx world cont),
 * A.write (5 args: arr idx val world cont),
 * BS.read (5 args: kind bs idx world cont), or
 * BS.write (6 args: kind bs idx val world cont). */
struct jc_arr_io {
  bool is_write;
  bool is_bs;
  int  bs_kind;
  struct jc_exp *kind_exp;
  struct jc_exp *head;
  struct jc_exp *arr;
  struct jc_exp *idx;
  struct jc_exp *val;
  struct jc_exp *world;
  struct jc_exp *cont;
  int nlams;
  int res_var;
  int w_var;
  struct jc_exp *body;
};

static bool
jc_match_arr_io(struct jc_exp *e, struct jc_arr_io *m)
{
  int n;
  struct jc_exp *h = jc_head(e, &n);
  if (h->kind != JE_PRIM)
    return false;
  enum node_tag t = jc_tag(h);
  if (t == T_ARR_READ && n == 4) {
    struct jc_exp **as = jc_args(e, 4, 0);
    m->is_write = false;
    m->is_bs    = false;
    m->bs_kind  = 0;
    m->kind_exp = 0;
    m->head  = h;
    m->arr   = as[0];
    m->idx   = as[1];
    m->val   = 0;
    m->world = as[2];
    m->cont  = as[3];
  } else if (t == T_ARR_WRITE && n == 5) {
    struct jc_exp **as = jc_args(e, 5, 0);
    m->is_write = true;
    m->is_bs    = false;
    m->bs_kind  = 0;
    m->kind_exp = 0;
    m->head  = h;
    m->arr   = as[0];
    m->idx   = as[1];
    m->val   = as[2];
    m->world = as[3];
    m->cont  = as[4];
  } else if (t == T_BS_READ && n == 5) {
    struct jc_exp **as = jc_args(e, 5, 0);
    if (as[0]->kind != JE_LIT || as[0]->ty != JT_INT || !jc_bs_kind_ok((int64_t)as[0]->bits))
      return false;
    m->is_write = false;
    m->is_bs    = true;
    m->bs_kind  = (int)as[0]->bits;
    m->kind_exp = as[0];
    m->head  = h;
    m->arr   = as[1];
    m->idx   = as[2];
    m->val   = 0;
    m->world = as[3];
    m->cont  = as[4];
  } else if (t == T_BS_WRITE && n == 6) {
    struct jc_exp **as = jc_args(e, 6, 0);
    if (as[0]->kind != JE_LIT || as[0]->ty != JT_INT || !jc_bs_kind_ok((int64_t)as[0]->bits))
      return false;
    m->is_write = true;
    m->is_bs    = true;
    m->bs_kind  = (int)as[0]->bits;
    m->kind_exp = as[0];
    m->head  = h;
    m->arr   = as[1];
    m->idx   = as[2];
    m->val   = as[3];
    m->world = as[4];
    m->cont  = as[5];
  } else {
    return false;
  }
  if (m->cont->kind == JE_LAM && m->cont->a->kind == JE_LAM) {
    m->nlams   = 2;
    m->res_var = m->cont->var;
    m->w_var   = m->cont->a->var;
    m->body    = m->cont->a->a;
  } else if (m->cont->kind == JE_LAM) {
    m->nlams   = 1;
    m->res_var = m->cont->var;
    m->w_var   = JC_NOVAR;
    m->body    = m->cont->a;
  } else {
    m->nlams   = 0;
    m->res_var = JC_NOVAR;
    m->w_var   = JC_NOVAR;
    m->body    = 0;
  }
  return true;
}

static struct jc_exp *
jc_rebuild_arr_io(const struct jc_arr_io *m, struct jc_exp *arr, struct jc_exp *idx,
                  struct jc_exp *val, struct jc_exp *world, struct jc_exp *cont)
{
  if (m->is_bs) {
    if (m->is_write) {
      struct jc_exp *as[6] = { m->kind_exp, arr, idx, val, world, cont };
      return jc_apps(m->head, as, 6);
    } else {
      struct jc_exp *as[5] = { m->kind_exp, arr, idx, world, cont };
      return jc_apps(m->head, as, 5);
    }
  }
  if (m->is_write) {
    struct jc_exp *as[5] = { arr, idx, val, world, cont };
    return jc_apps(m->head, as, 5);
  } else {
    struct jc_exp *as[4] = { arr, idx, world, cont };
    return jc_apps(m->head, as, 4);
  }
}

/* True if v only ever appears in e as a bare JE_VAR in tail position
 * (never inside a non-tail expression, lambda, letrec, or case scrutinee). */
static bool
jc_is_join_var(int v, struct jc_exp *e, int *count)
{
  enum node_tag op;
  struct jc_exp *a, *b;
  switch (e->kind) {
  case JE_VAR:
    if (e->var == v)
      (*count)++;
    return true;
  case JE_CASE:
    if (jc_has_fv(e->a, v))
      return false;
    for (int j = 0; j < e->narms; j++) {
      bool shadowed = false;
      for (int i = 0; i < e->arms[j].n; i++)
        if (e->arms[j].vars[i] == v)
          shadowed = true;
      if (!shadowed && !jc_is_join_var(v, e->arms[j].rhs, count))
        return false;
    }
    return !e->b || jc_is_join_var(v, e->b, count);
  case JE_LET1:
    if (jc_has_fv(e->a, v)) {
      if (!jc_is_join_let(e) || !jc_is_join_var(v, e->a, count))
        return false;
    }
    return e->var == v || jc_is_join_var(v, e->b, count);
  case JE_APP: {
    if (jc_prim2(e, &op, &a, &b) && op == T_SEQ)
      return !jc_has_fv(a, v) && jc_is_join_var(v, b, count);
    struct jc_arr_io am;
    if (jc_match_arr_io(e, &am)) {
      if (jc_has_fv(am.arr, v) || jc_has_fv(am.idx, v) ||
          (am.val && jc_has_fv(am.val, v)) || jc_has_fv(am.world, v))
        return false;
      if (am.nlams == 2)
        return am.res_var == v || am.w_var == v || jc_is_join_var(v, am.body, count);
      return !jc_has_fv(am.cont, v);
    }
    return !jc_has_fv(e, v);
  }
  default:
    return !jc_has_fv(e, v);
  }
}

/* True if let v = a in b can be compiled as a 0-argument join point:
 * v only appears as a bare variable in tail position of b (at least once). */
static bool
jc_is_join_let(struct jc_exp *e)
{
  int count = 0;
  return e->kind == JE_LET1 && jc_is_join_var(e->var, e->b, &count) && count > 0;
}

/* Does the function, with arity parameters, call itself in tail position? */
static bool
jc_has_tail_self_call(int self, int arity, struct jc_exp *e)
{
  enum node_tag op;
  struct jc_exp *a, *b;
  switch (e->kind) {
  case JE_CASE:
    for (int j = 0; j < e->narms; j++)
      if (jc_has_tail_self_call(self, arity, e->arms[j].rhs))
        return true;
    return e->b && jc_has_tail_self_call(self, arity, e->b);
  case JE_LET1:
    return (jc_is_join_let(e) && jc_has_tail_self_call(self, arity, e->a)) ||
           (e->var != self && jc_has_tail_self_call(self, arity, e->b));
  case JE_APP: {
    if (jc_prim2(e, &op, &a, &b) && op == T_SEQ)
      return jc_has_tail_self_call(self, arity, b);
    struct jc_arr_io am;
    if (jc_match_arr_io(e, &am)) {
      if (am.nlams == 2)
        return am.res_var != self && am.w_var != self && jc_has_tail_self_call(self, arity, am.body);
      return false;
    }
    int n;
    struct jc_exp *h = jc_head(e, &n);
    return h->kind == JE_VAR && h->var == self && n == arity;
  }
  default:
    return false;
  }
}

/*****************************************************************************/
/* Code generation.  arity is the number of arguments on the spine, which is
 * above the slots; it is 0 in a self loop, which has the arguments in slots. */

enum jc_pio_mode { JPR_UNBOX, JPR_NODE, JPR_TAIL };

static void jc_to_r0(int arity, int depth, struct jc_env *env, struct jc_exp *e);
static void jc_push_exp(int arity, int depth, struct jc_env *env, struct jc_exp *e);
static struct jc_exp *jc_subst(int v, struct jc_exp *repl, struct jc_exp *e);
static struct jc_env *jc_emit_pio_read(int arity, int depth, struct jc_env *env, struct jc_exp *e,
                                       const struct jc_pio_read *pr, enum jc_pio_mode mode, int ty);

static NORETURN void
jc_unsupported(void)
{
  jc_fail("unsupported expression in non-tail position");
}

static void
jc_load_ref_to(int reg, int depth, int idx, struct jc_exp *e)
{
  struct jc_block *b = jc_emit_r(JB_LOAD_REF, reg);
  b->a = depth - 1 - jc_cg.self_slot;
  b->b = idx;
  if (e->kind == JE_VAR) {
    b->var = e->var;
  } else {
    b->ty = e->ty;
    b->imm = e->bits;
  }
}

static void
jc_load_var_to(int reg, int depth, struct jc_env *env, struct jc_exp *e)
{
  struct jc_env *x = jc_lookup(env, e->var);
  struct jc_block *b;
  if (!x) {
    static char msg[64];
    snprintf(msg, sizeof msg, "unbound variable %s", jc_varname(e->var));
    jc_fail(msg);
  }
  switch (x->kind) {
  case JN_DIRECT:
    b = jc_emit_r(JB_LOAD_DIRECT, reg);
    b->a = depth - 1 - x->ix;
    b->var = e->var;
    break;
  case JN_SLOT:
    b = jc_emit_r(JB_LOAD_SLOT, reg);
    b->a = depth - 1 - x->ix;
    b->var = e->var;
    break;
  case JN_PARAM:
    b = jc_emit_r(JB_LOAD_ARG, reg);
    b->a = depth + x->ix;
    b->b = x->ix;
    b->var = e->var;
    break;
  default:
    jc_load_ref_to(reg, depth, jc_add_ref(x->ref), e);
    break;
  }
}

/* Load an expression that needs no cell. */
static void
jc_load_leaf_to(int reg, int depth, struct jc_env *env, struct jc_exp *e)
{
  switch (e->kind) {
  case JE_VAR:
    jc_load_var_to(reg, depth, env, e);
    break;
  case JE_CON:
    jc_emit_r(JB_LOAD_CON, reg)->imm = e->node.node_bits;
    break;
  case JE_PRIM:
    jc_emit_r(JB_LOAD_PRIM, reg)->imm = e->node.node_bits;
    break;
  case JE_LIT:
    jc_load_ref_to(reg, depth, jc_add_ref(e->node), e);
    break;
  default:
    jc_unsupported();
  }
}

/* Allocate a cell, for MKAP or BOX. */
static void
jc_alloc1(struct jc_block *b)
{
  b->l1 = jc_fresh_lbl();
  b->l2 = jc_fresh_lbl();
  jc_stub_l(JB_LABEL, b->l1);
  jc_emit_to(&jc_cg.stubs, JB_ALLOC1_SLOW);
  jc_stub_l(JB_JUMP, b->l2);
}

/* Put the unboxed value in R0, of type ty, in a new value node, and push it. */
static void
jc_box_r0(int ty)
{
  struct jc_block *b = jc_emit(JB_BOX);
  b->ty = (uint8_t)ty;
  jc_alloc1(b);
}

/* Evaluate x, the first argument of a seq. */
static struct jc_env *
jc_seq_arg(int arity, int depth, struct jc_env *env, struct jc_exp *x)
{
  if (jc_is_whnf(x))
    return env;
  if (x->kind == JE_VAR) {
    struct jc_env *v = jc_lookup(env, x->var);
    if (v && v->kind != JN_REF && v->ev)
      return env;
    if (v && v->kind == JN_DIRECT) {
      /* Evaluate the variable and update its slot with the value.
       * For a constructor with fields, or a PAP, the evaluator returns just the head
       * and leaves the spine on the stack; then the value is the outermost cell
       * of the spine, i.e., the cell just below the stack pointer before the call. */
      struct jc_block *b = jc_emit_a(JB_SEQ_DIRECT, depth - 1 - v->ix);
      b->var = x->var;
      b->l1 = jc_fresh_lbl();
      b->l2 = depth;
      b->l3 = jc_cg.cpush;
      return jc_mark_evaluated(x->var, env);
    }
  }
  {
    struct jc_pio_read pr;
    if (jc_match_pio_read(x, &pr)) {
      if (pr.is_bs)
        return jc_emit_pio_read(arity, depth, env, x, &pr, JPR_UNBOX, pr.val_ty);
      env = jc_emit_pio_read(arity, depth, env, x, &pr, JPR_NODE, 0);
      struct jc_block *se = jc_emit(JB_SEQ_EVAL);
      se->a = depth;
      se->b = jc_cg.cpush;
      return env;
    }
  }
  jc_emit(JB_SEQ_ARG);
  jc_to_r0(arity, depth, env, x);
  struct jc_block *se = jc_emit(JB_SEQ_EVAL);
  se->a = depth;
  se->b = jc_cg.cpush;
  if (x->kind == JE_VAR)
    env = jc_mark_evaluated(x->var, env);
  return env;
}

/* True if w fits in an ARM64 ADD/SUB/CMP/CMN 12-bit immediate (+0..4095 or -1..-4095). */
static bool
jc_is_addimm(uint64_t w)
{
  return w < 4096 || ((uint64_t)0 - w) < 4096;
}

/* True if the binary op can use literal b directly as an immediate operand. */
static bool
jc_can_imm_op(struct jc_prim p, struct jc_exp *b)
{
  if (b->kind != JE_LIT || p.cls != JP_ARITH2 || (p.ty != JT_INT && p.ty != JT_INT64))
    return false;
  switch (p.code) {
  case JI_ADD: case JI_SUB:
    return jc_is_addimm(b->bits);
  case JI_SHL: case JI_SHR: case JI_SAR:
    return true;
  default:
    return false;
  }
}

/* True if e can be unboxed directly into JR_T0 without clobbering JR_R0 or calling L_evala. */
static bool
jc_is_simple_rhs(struct jc_env *env, struct jc_exp *e)
{
  return e->kind == JE_LIT || (e->kind == JE_VAR && jc_is_evaluated(env, e->var));
}

/* True if jc_unboxed_sd(e) makes no L_evala calls (so JR_T2/JR_T3 survive it). */
static bool
jc_no_call(struct jc_env *env, struct jc_exp *e)
{
  enum node_tag op;
  struct jc_exp *a, *b;
  if (jc_prim2(e, &op, &a, &b) && op == T_SEQ) {
    bool a_ok = a->kind == JE_LIT || a->kind == JE_PRIM ||
                (a->kind == JE_VAR && jc_is_evaluated(env, a->var));
    return a_ok && jc_no_call(env, b);
  }
  if (e->kind == JE_LIT)
    return true;
  if (e->kind == JE_VAR)
    return jc_is_evaluated(env, e->var);
  if (jc_prim2(e, &op, &a, &b) && jc_is_arith2(jc_prim(op)))
    return jc_no_call(env, a) && jc_no_call(env, b);
  if (jc_prim1(e, &op, &a) && jc_prim(op).cls == JP_ARITH1)
    return jc_no_call(env, a);
  return false;
}

static uint8_t
jc_flip_cond(uint8_t c)
{
  switch (c) {
  case JC_LT:  return JC_GT;
  case JC_LE:  return JC_GE;
  case JC_GT:  return JC_LT;
  case JC_GE:  return JC_LE;
  case JC_LO:  return JC_HI;
  case JC_LS:  return JC_HS;
  case JC_HI:  return JC_LO;
  case JC_HS:  return JC_LS;
  case JC_FLT: return JC_FGT;
  case JC_FLE: return JC_FGE;
  case JC_FGT: return JC_FLT;
  case JC_FGE: return JC_FLE;
  default:     return c;
  }
}

/* Unbox a simple leaf (literal or already-evaluated variable) into reg (JR_R0 or JR_T0). */
static void
jc_unboxed_leaf(int depth, struct jc_env *env, struct jc_exp *e, int reg)
{
  if (e->kind == JE_LIT) {
    struct jc_block *k = jc_emit_r(JB_IMM, reg);
    k->ty = e->ty;
    k->imm = e->bits;
    return;
  }
  if (e->var == jc_cg.r0_var) {
    if (reg != JR_R0)
      jc_emit_r(JB_SAVE, reg);
    return;
  }
  struct jc_env *v = jc_lookup(env, e->var);
  static const int ops[3] = {
    [JN_PARAM]  = JB_UNBOX_EVALED_ARG,
    [JN_SLOT]   = JB_UNBOX_EVALED_SLOT,
    [JN_DIRECT] = JB_UNBOX_EVALED_DIRECT,
  };
  struct jc_block *k = jc_emit_r(ops[v->kind], reg);
  k->a = v->kind == JN_PARAM ? depth + v->ix : depth - 1 - v->ix;
  k->b = v->ix;
  k->var = e->var;
  if (v->kind != JN_DIRECT)
    k->l1 = jc_fresh_lbl();
  if (reg == JR_R0)
    jc_cg.r0_var = e->var;
}

static void
jc_emit_arith2(int depth, enum node_tag op, struct jc_prim p, int rhs_in_t0, int reg, struct jc_exp *rhs_exp)
{
  struct jc_block *k = jc_emit_a(JB_ARITH2, (int)op);
  k->ty = p.ty;
  k->b = rhs_in_t0;
  k->reg = (uint8_t)reg;
  k->l1 = k->l2 = k->l3 = -1;
  if (p.cls == JP_DIV) {
    bool need_div0 = !(rhs_exp && rhs_exp->kind == JE_LIT && rhs_exp->bits != 0);
    bool need_ovf = p.code == JD_SQUOT && !(rhs_exp && rhs_exp->kind == JE_LIT && rhs_exp->bits != ~(uint64_t)0);
    if (need_div0) {
      k->l1 = jc_fresh_lbl();
      jc_stub_l(JB_LABEL, k->l1);
      struct jc_block *dbz = jc_emit_to(&jc_cg.stubs, JB_DIVIDE_BY_ZERO);
      if (jc_cg.self_loop)
        dbz->a = depth;
      jc_emit_to(&jc_cg.stubs, JB_TAIL_JUMP)->a = JH_DIV0;
    }
    if (need_ovf) {
      k->l2 = jc_fresh_lbl();
      k->l3 = jc_fresh_lbl();
      jc_stub_l(JB_LABEL, k->l2);
      struct jc_block *ovf = jc_emit_to(&jc_cg.stubs, JB_OVERFLOW);
      if (jc_cg.self_loop)
        ovf->a = depth;
      jc_emit_to(&jc_cg.stubs, JB_TAIL_JUMP)->a = JH_OVF;
    }
  }
}

/* Evaluate an expression to its unboxed value in R0, and return env updated
 * with the variables that became known to be evaluated.
 * save_depth is how many of {JR_T2, JR_T3} are currently holding outer saved LHS values.
 * The value of a variable is the payload of its value node, whatever its type. */
static struct jc_env *
jc_unboxed_sd(int arity, int depth, struct jc_env *env, struct jc_exp *e, int ty, int save_depth)
{
  enum node_tag op;
  struct jc_exp *a, *b;
  struct jc_prim p;
  struct jc_block *k;

  struct jc_exp *id_inner;
  int id_ty;
  if (jc_arith_identity(e, &id_inner, &id_ty))
    return jc_unboxed_sd(arity, depth, env, id_inner, id_ty, save_depth);
  if (jc_prim2(e, &op, &a, &b) && op == T_SEQ) {
    env = jc_seq_arg(arity, depth, env, a);
    return jc_unboxed_sd(arity, depth, env, b, ty, save_depth);
  }
  if (e->kind == JE_LIT) {
    jc_unboxed_leaf(depth, env, e, JR_R0);
    return env;
  }
  if (e->kind == JE_VAR) {
    struct jc_env *v = jc_lookup(env, e->var);
    if (v && v->kind != JN_REF) {
      if (v->ev) {
        jc_unboxed_leaf(depth, env, e, JR_R0);
        return env;
      }
      static const int ops[3] = {
        [JN_PARAM]  = JB_EVAL_UNBOX_ARG,
        [JN_SLOT]   = JB_EVAL_UNBOX_SLOT,
        [JN_DIRECT] = JB_EVAL_UNBOX_DIRECT,
      };
      k = jc_emit_a(ops[v->kind], v->kind == JN_PARAM ? depth + v->ix : depth - 1 - v->ix);
      k->b = v->ix;
      k->ty = (uint8_t)ty;
      k->l2 = depth;
      k->l3 = jc_cg.cpush;
      k->var = e->var;
      jc_cg.r0_var = e->var;
      return jc_mark_evaluated(e->var, env);
    }
    jc_to_r0(arity, depth, env, e);
    k = jc_emit(JB_EVAL_UNBOX);
    k->a = depth;
    k->b = jc_cg.cpush;
    return env;
  }
  if (jc_prim2(e, &op, &a, &b) && jc_is_arith2(p = jc_prim(op))) {
    int ty0 = jc_prim_arg_ty(op, p, 0);
    int ty1 = jc_prim_arg_ty(op, p, 1);
    /* If LHS is a literal and RHS is not, evaluate RHS first (a literal cannot
     * fail or diverge) and avoid saving LHS across RHS. */
    if (a->kind == JE_LIT && b->kind != JE_LIT) {
      env = jc_unboxed_sd(arity, depth, env, b, ty1, save_depth);
      if (p.cls == JP_ARITH2 && p.code == JI_ADD && jc_can_imm_op(p, a)) {
        k = jc_emit_a(JB_ARITH2_IMM, (int)op);
        k->ty = p.ty;
        k->imm = a->bits;
        return env;
      }
      jc_unboxed_leaf(depth, env, a, JR_T0);
      jc_emit_arith2(depth, op, p, 0, JR_T0, b);
      return env;
    }
    env = jc_unboxed_sd(arity, depth, env, a, ty0, save_depth);
    if (jc_can_imm_op(p, b)) {
      k = jc_emit_a(JB_ARITH2_IMM, (int)op);
      k->ty = p.ty;
      k->imm = b->bits;
      return env;
    }
    if (jc_is_simple_rhs(env, b)) {
      jc_unboxed_leaf(depth, env, b, JR_T0);
      jc_emit_arith2(depth, op, p, 1, JR_R0, b);
      return env;
    }
    if (jc_no_call(env, b) && save_depth < 2) {
      int sreg = save_depth == 0 ? JR_T2 : JR_T3;
      jc_emit_r(JB_SAVE, sreg);
      env = jc_unboxed_sd(arity, depth, env, b, ty1, save_depth + 1);
      jc_emit_arith2(depth, op, p, 0, sreg, b);
      return env;
    }
    jc_emit_r(JB_SAVE, JR_R0);
    jc_cg.cpush++;
    env = jc_unboxed_sd(arity, depth, env, b, ty1, save_depth);
    jc_cg.cpush--;
    jc_emit_arith2(depth, op, p, 0, JR_R0, b);
    return env;
  }
  if (jc_prim1(e, &op, &a) && (p = jc_prim(op)).cls == JP_ARITH1) {
    env = jc_unboxed_sd(arity, depth, env, a, jc_prim_arg_ty(op, p, 0), save_depth);
    k = jc_emit_a(JB_ARITH1, (int)op);
    k->ty = p.ty;
    if (p.code == JU_TO_INT) {
      int lslow = jc_fresh_lbl();
      int ldone = jc_fresh_lbl();
      int lovf  = jc_fresh_lbl();
      k->l1 = lslow;
      k->l2 = ldone;
      jc_stub_l(JB_LABEL, lslow);
      struct jc_block *sb = jc_emit_to(&jc_cg.stubs, JB_TO_INT_SLOW);
      sb->ty = p.ty2;
      sb->l1 = lovf;
      sb->l2 = ldone;
      jc_stub_l(JB_LABEL, lovf);
      struct jc_block *ovf = jc_emit_to(&jc_cg.stubs, JB_OVERFLOW);
      if (jc_cg.self_loop)
        ovf->a = depth;
      jc_emit_to(&jc_cg.stubs, JB_TAIL_JUMP)->a = JH_OVF;
    }
    return env;
  }
  {
    const struct ffi_entry *fe;
    struct jc_exp *as[JC_MAX_CCALL_ARGS];
    int n, ret_ty;
    if (jc_direct_ffi(env, e, &fe, as, &n, &ret_ty)) {
      for (int i = 0; i < n; i++) {
        int aty = jc_ffi_ty(fe->ffi_sig[1 + i]);
        env = jc_unboxed_sd(arity, depth, env, as[i], aty, 0);
        if (i + 1 < n) {
          jc_emit_r(JB_SAVE, JR_R0);
          jc_cg.cpush++;
        }
      }
      int lrnf = jc_fresh_lbl();
      k = jc_emit(JB_CCALL);
      k->ty = (uint8_t)ret_ty;
      k->imm = (uint64_t)(uintptr_t)fe;
      k->l1 = lrnf;
      jc_stub_l(JB_LABEL, lrnf);
      struct jc_block *ra = jc_emit_to(&jc_cg.stubs, JB_RNF_ABORT);
      ra->a = depth;
      ra->b = jc_cg.cpush;
      jc_cg.cpush -= (n > 0 ? n - 1 : 0);
      return env;
    }
  }
  {
    struct jc_pio_read pr;
    if (jc_match_pio_read(e, &pr))
      return jc_emit_pio_read(arity, depth, env, e, &pr, JPR_UNBOX, pr.is_bs ? pr.val_ty : ty);
  }
  jc_to_r0(arity, depth, env, e);
  k = jc_emit(JB_EVAL_UNBOX);
  k->a = depth;
  k->b = jc_cg.cpush;
  return env;
}

static struct jc_env *
jc_unboxed(int arity, int depth, struct jc_env *env, struct jc_exp *e, int ty)
{
  return jc_unboxed_sd(arity, depth, env, e, ty, 0);
}

/* Build the graph of the expression in the block of cells, from cell idx.
 * Returns the next unused cell. */
static int
jc_fast_app(int arity, int depth, struct jc_env *env, int idx, struct jc_exp *e)
{
  int ty;
  e = jc_unwrap_boxed_id(env, e);
  if (jc_boxed_safe_arith(env, e) && jc_unboxed_ty(env, e, &ty)) {
    (void)jc_unboxed(arity, depth, env, e, ty);
    jc_emit_a(JB_STORE_VALUE, idx)->ty = (uint8_t)ty;
    return idx + 1;
  }
  if (e->kind != JE_APP)
    return idx;
  int ck;
  struct jc_exp *c0, *c1;
  if (jc_is_compact2(e, &ck, &c0, &c1)) {
    c0 = jc_unwrap_boxed_id(env, c0);
    c1 = jc_unwrap_boxed_id(env, c1);
    int next1 = c0->kind == JE_APP ? jc_fast_app(arity, depth, env, idx + 1, c0) : idx + 1;
    int next2 = c1->kind == JE_APP ? jc_fast_app(arity, depth, env, next1, c1) : next1;
    if (c0->kind == JE_APP)
      jc_emit_r(JB_CELL_ADDR, JR_T0)->a = idx + 1;
    else
      jc_load_leaf_to(JR_T0, depth, env, c0);
    if (c1->kind == JE_APP)
      jc_emit_r(JB_CELL_ADDR, JR_T1)->a = next1;
    else
      jc_load_leaf_to(JR_T1, depth, env, c1);
    jc_emit_a(JB_STORE_COMPACT2, idx)->b = ck;
    return next2;
  }
  struct jc_exp *f = jc_unwrap_boxed_id(env, e->a);
  struct jc_exp *a = jc_unwrap_boxed_id(env, e->b);
  int next1 = f->kind == JE_APP ? jc_fast_app(arity, depth, env, idx + 1, f) : idx + 1;
  int next2 = a->kind == JE_APP ? jc_fast_app(arity, depth, env, next1, a) : next1;
  if (f->kind == JE_APP)
    jc_emit_r(JB_CELL_ADDR, JR_T0)->a = idx + 1;
  else
    jc_load_leaf_to(JR_T0, depth, env, f);
  if (a->kind == JE_APP)
    jc_emit_r(JB_CELL_ADDR, JR_T1)->a = next1;
  else
    jc_load_leaf_to(JR_T1, depth, env, a);
  jc_emit_a(JB_STORE_AP, idx);
  return next2;
}

/* Generate code with gen, and put it after the stubs. */
#define JC_STUB(gen) do {                               \
    struct jc_blist saved_ = jc_cg.code;                \
    int saved_r0_ = jc_cg.r0_var;                       \
    jc_cg.code = (struct jc_blist){ 0, 0 };             \
    jc_cg.r0_var = JC_NOVAR;                            \
    gen;                                                \
    struct jc_blist stub_ = jc_cg.code;                 \
    jc_cg.code = saved_;                                \
    jc_cg.r0_var = saved_r0_;                           \
    jc_append(&jc_cg.stubs, stub_);                     \
  } while (0)

/* Compile an expression into R0, using a single contiguous bump check on the
 * fast path and an out-of-line per-cell fallback on the slow path. */
static void
jc_to_r0(int arity, int depth, struct jc_env *env, struct jc_exp *e)
{
  e = jc_unwrap_boxed_id(env, e);
  int k = jc_count_apps(env, e);
  if (k == 0) {
    jc_load_leaf_to(JR_R0, depth, env, e);
  } else if (k > 255) {
    jc_push_exp(arity, depth, env, e);
    jc_emit_r(JB_POP, JR_R0);
  } else {
    int lslow = jc_fresh_lbl();
    int ljoin = jc_fresh_lbl();
    jc_emit_a(JB_ALLOC_BLOCK, k)->l1 = lslow;
    (void)jc_fast_app(arity, depth, env, 0, e);
    jc_emit_a(JB_TAKE_BLOCK, k);
    jc_emit_l(JB_LABEL, ljoin);
    JC_STUB({
        jc_emit_l(JB_LABEL, lslow);
        jc_emit_a(JB_SLOW_BLOCK, k);
        jc_push_exp(arity, depth, env, e);
        jc_emit_r(JB_POP, JR_R0);
        jc_emit_l(JB_JUMP, ljoin);
      });
  }
}

/* Build the graph of the expression, and push it. */
static void
jc_push_exp(int arity, int depth, struct jc_env *env, struct jc_exp *e)
{
  int ty;
  e = jc_unwrap_boxed_id(env, e);
  jc_note_depth(depth + 1);
  switch (e->kind) {
  case JE_VAR:
    jc_load_var_to(JR_T0, depth, env, e);
    jc_emit_r(JB_PUSH, JR_T0);
    break;
  case JE_CON:
    jc_emit(JB_PUSH_CON)->imm = e->node.node_bits;
    break;
  case JE_PRIM:
    jc_emit(JB_PUSH_PRIM)->imm = e->node.node_bits;
    break;
  case JE_LIT:
    jc_load_ref_to(JR_T0, depth, jc_add_ref(e->node), e);
    jc_emit_r(JB_PUSH, JR_T0);
    break;
  case JE_APP: {
    int ck;
    struct jc_exp *c0, *c1;
    if (jc_boxed_safe_arith(env, e) && jc_unboxed_ty(env, e, &ty)) {
      (void)jc_unboxed(arity, depth, env, e, ty);
      jc_box_r0(ty);
    } else if (jc_is_compact2(e, &ck, &c0, &c1)) {
      jc_push_exp(arity, depth, env, c0);
      jc_push_exp(arity, depth + 1, env, c1);
      jc_alloc1(jc_emit_a(JB_MKCOMPACT2, ck));
    } else {
      jc_push_exp(arity, depth, env, e->a);
      jc_push_exp(arity, depth + 1, env, e->b);
      jc_alloc1(jc_emit(JB_MKAP));
    }
    break;
  }
  default:
    jc_unsupported();
  }
}

/* True if no intermediate node on the left spine of e is folded by
 * jc_boxed_safe_arith, so jc_fast_app lays out all n-1 spine cells contiguously. */
static bool
jc_spine_plain(struct jc_env *env, struct jc_exp *e)
{
  int ck;
  struct jc_exp *c0, *c1;
  for (struct jc_exp *p = e->a; p->kind == JE_APP; p = p->a)
    if (jc_boxed_safe_arith(env, p) || jc_is_compact2(p, &ck, &c0, &c1))
      return false;
  return true;
}

/* Compile a tail compact C_0_2 / C_1_2 application: allocate only the child
 * cells (0 when both fields are leaves), overwrite the redex with (e0|1, e1|ck),
 * pop all slots including the redex, and return R0 = redex directly via JH_RET. */
static void
jc_tail_compact2(int arity, int depth, struct jc_env *env, int ck, struct jc_exp *c0, struct jc_exp *c1)
{
  c0 = jc_unwrap_boxed_id(env, c0);
  c1 = jc_unwrap_boxed_id(env, c1);
  int k = jc_count_apps(env, c0) + jc_count_apps(env, c1);
  int pop = depth + arity;
  if (k > 255) {
    jc_push_exp(arity, depth, env, c0);
    jc_push_exp(arity, depth + 1, env, c1);
    jc_emit(JB_POP_PAIR);
    jc_emit_a(JB_RETURN_COMPACT2, pop)->b = ck;
    jc_emit_a(JB_TAIL_JUMP, JH_RET);
    return;
  }
  int lslow = 0;
  if (k > 0) {
    lslow = jc_fresh_lbl();
    jc_emit_a(JB_ALLOC_BLOCK, k)->l1 = lslow;
    int next1 = c0->kind == JE_APP ? jc_fast_app(arity, depth, env, 0, c0) : 0;
    if (c1->kind == JE_APP)
      (void)jc_fast_app(arity, depth, env, next1, c1);
  }
  if (c0->kind == JE_APP)
    jc_emit_r(JB_CELL_ADDR, JR_T0)->a = 0;
  else
    jc_load_leaf_to(JR_T0, depth, env, c0);
  if (c1->kind == JE_APP)
    jc_emit_r(JB_CELL_ADDR, JR_T1)->a = c0->kind == JE_APP ? jc_count_apps(env, c0) : 0;
  else
    jc_load_leaf_to(JR_T1, depth, env, c1);
  if (k > 0)
    jc_emit_a(JB_BUMP, k);
  jc_emit_a(JB_RETURN_COMPACT2, pop)->b = ck;
  jc_emit_a(JB_TAIL_JUMP, JH_RET);
  if (k > 0) {
    JC_STUB({
        jc_emit_l(JB_LABEL, lslow);
        jc_emit_a(JB_SLOW_BLOCK, k);
        jc_push_exp(arity, depth, env, c0);
        jc_push_exp(arity, depth + 1, env, c1);
        jc_emit(JB_POP_PAIR);
        jc_emit_a(JB_RETURN_COMPACT2, pop)->b = ck;
        jc_emit_a(JB_TAIL_JUMP, JH_RET);
      });
  }
}

enum jc_tail_kind { JTK_TOP, JTK_CON, JTK_JIT, JTK_UNWIND };

/* Compile a tail application f a by allocating only the child cells,
 * overwriting the redex node with (f, a), leaving the redex on top of the
 * stack, and f in R0.  tk selects the fast-path exit:
 *  - JTK_CON: push con_n-1 spine cells and return directly via JH_RET;
 *  - JTK_JIT: push tail_n-1 spine cells, check slice, and jump directly to JIT code;
 *  - JTK_UNWIND: pre-push tail_n-1 spine cells and jump to JH_TOP with head in R0;
 *  - JTK_TOP: jump to JH_TOP as usual. */
static void
jc_tail_app(int arity, int depth, struct jc_env *env, struct jc_exp *e,
            enum jc_tail_kind tk, struct jc_exp *head, int tail_n, NODEPTR jit_fn)
{
  struct jc_exp *f = jc_unwrap_boxed_id(env, e->a);
  struct jc_exp *a = jc_unwrap_boxed_id(env, e->b);
  int k = jc_count_apps(env, e) - 1; /* child cells only; the root overwrites the redex */
  int pop = depth + arity - 1;
  if (k > 255) {
    jc_push_exp(arity, depth, env, f);
    jc_push_exp(arity, depth + 1, env, a);
    jc_emit(JB_POP_PAIR);
    jc_emit_a(JB_OVERWRITE_REDEX, pop);
    jc_emit_a(JB_TAIL_JUMP, JH_TOP);
    return;
  }
  int lslow = 0, ljoin = 0;
  if (k > 0) {
    lslow = jc_fresh_lbl();
    if (tk == JTK_TOP)
      ljoin = jc_fresh_lbl();
    jc_emit_a(JB_ALLOC_BLOCK, k)->l1 = lslow;
    int next1 = f->kind == JE_APP ? jc_fast_app(arity, depth, env, 0, f) : 0;
    if (a->kind == JE_APP)
      (void)jc_fast_app(arity, depth, env, next1, a);
  }
  if (f->kind == JE_APP)
    jc_emit_r(JB_CELL_ADDR, JR_T0)->a = 0;
  else
    jc_load_leaf_to(JR_T0, depth, env, f);
  if (a->kind == JE_APP)
    jc_emit_r(JB_CELL_ADDR, JR_T1)->a = f->kind == JE_APP ? jc_count_apps(env, f) : 0;
  else
    jc_load_leaf_to(JR_T1, depth, env, a);
  if (k > 0)
    jc_emit_a(JB_BUMP, k);
  if (tk == JTK_UNWIND && head->kind == JE_VAR)
    jc_load_leaf_to(JR_T3, depth, env, head);
  jc_emit_a(JB_OVERWRITE_REDEX, pop);
  switch (tk) {
  case JTK_CON:
    if (tail_n >= 2) {
      struct jc_block *rc = jc_emit_a(JB_RETURN_CON, tail_n);
      rc->imm = head->node.node_bits;
    }
    jc_emit_a(JB_TAIL_JUMP, JH_RET);
    break;
  case JTK_JIT: {
    struct jc_block *tj = jc_emit_a(JB_TAIL_JIT, tail_n);
    tj->imm = jit_fn.node_bits;
    tj->l1 = jc_yield_lbl();
    break;
  }
  case JTK_UNWIND: {
    struct jc_block *ps = jc_emit_a(JB_PUSH_SPINE, tail_n);
    ps->b = head->kind == JE_PRIM;
    if (ps->b)
      ps->imm = head->node.node_bits;
    jc_emit_a(JB_TAIL_JUMP, JH_TOP);
    break;
  }
  default:
    if (k > 0)
      jc_emit_l(JB_LABEL, ljoin);
    jc_emit_a(JB_TAIL_JUMP, JH_TOP);
    break;
  }
  if (k > 0) {
    JC_STUB({
        jc_emit_l(JB_LABEL, lslow);
        jc_emit_a(JB_SLOW_BLOCK, k);
        jc_push_exp(arity, depth, env, f);
        jc_push_exp(arity, depth + 1, env, a);
        jc_emit(JB_POP_PAIR);
        jc_emit_a(JB_OVERWRITE_REDEX, pop);
        if (tk == JTK_TOP)
          jc_emit_l(JB_JUMP, ljoin);
        else
          jc_emit_a(JB_TAIL_JUMP, (tk == JTK_CON && tail_n == 1) ? JH_RET : JH_TOP);
      });
  }
}

/* Open-code IO.performIO (A.read arr idx) or IO.performIO (BS.read kind bs idx).
 *   JPR_UNBOX: unboxed scalar of type ty in JR_R0 (BS.read, or A.read + EVAL_UNBOX_R0).
 *   JPR_NODE:  NODEPTR in JR_R0 (!is_bs; for CASE scrutinee, strict LET1, or seq).
 *   JPR_TAIL:  !is_bs in tail position (SETIND_REDEX + JH_TOP). */
static struct jc_env *
jc_emit_pio_read(int arity, int depth, struct jc_env *env, struct jc_exp *e,
                 const struct jc_pio_read *pr, enum jc_pio_mode mode, int ty)
{
  env = jc_unboxed(arity, depth, env, pr->idx, JT_INT);
  int idx_save_reg = (pr->arr->kind == JE_VAR && jc_is_evaluated(env, pr->arr->var)) ? JR_T2 : JR_R0;
  jc_emit_r(JB_SAVE, idx_save_reg);
  if (idx_save_reg == JR_R0)
    jc_cg.cpush++;
  env = jc_unboxed_sd(arity, depth, env, pr->arr, pr->is_bs ? JT_FORPTR : JT_ARR,
                      idx_save_reg == JR_T2 ? 1 : 0);
  if (idx_save_reg == JR_R0)
    jc_cg.cpush--;
  int lrnf = jc_fresh_lbl();
  struct jc_block *k = jc_emit(pr->is_bs ? JB_PIO_BS_READ : JB_PIO_ARR_READ);
  k->reg = (uint8_t)idx_save_reg;
  k->a = pr->bs_kind;
  k->l2 = lrnf;
  jc_stub_l(JB_LABEL, lrnf);
  struct jc_block *ra = jc_emit_to(&jc_cg.stubs, JB_RNF_ABORT);
  ra->a = depth;
  ra->b = jc_cg.cpush;
  if (!pr->is_bs && mode == JPR_UNBOX) {
    struct jc_block *eu = jc_emit(JB_EVAL_UNBOX_R0);
    eu->ty = (uint8_t)ty;
    eu->a = depth;
    eu->b = jc_cg.cpush;
  }
#if WANT_BOUNDSCHECK
  int lerr = jc_fresh_lbl();
  k->l1 = lerr;
  if (mode == JPR_TAIL) {
    JC_STUB({
        jc_emit_l(JB_LABEL, lerr);
        jc_tail_app(arity, depth, env, e, JTK_TOP, 0, 0, NIL_NODEPTR);
      });
  } else {
    int ldone = jc_fresh_lbl();
    jc_emit_l(JB_LABEL, ldone);
    JC_STUB({
        jc_emit_l(JB_LABEL, lerr);
        jc_to_r0(arity, depth, env, e);
        if (mode == JPR_UNBOX) {
          struct jc_block *eb = jc_emit(JB_EVAL_UNBOX);
          eb->a = depth;
          eb->b = jc_cg.cpush;
        }
        jc_emit_l(JB_JUMP, ldone);
      });
  }
#else
  (void)e;
#endif
  if (mode == JPR_TAIL) {
    jc_emit_a(JB_SETIND_REDEX, depth + arity);
    jc_emit_a(JB_TAIL_JUMP, JH_TOP);
  }
  return env;
}

/* The self loop of a function: its name, arity, and the label of the loop. */
struct jc_loop { int self, arity, label; };

/* The right hand side of the arm for constructor k without fields. */
static struct jc_exp *
jc_find_arm(struct jc_exp *e, int k)
{
  for (int j = 0; j < e->narms; j++)
    if (e->arms[j].k == k && e->arms[j].n == 0)
      return e->arms[j].rhs;
  return 0;
}

/* Evaluate operands of a comparison (JP_CMP or JP_ORD) and emit the compare.
 * Sets *swapped if literal a and non-literal b were swapped. */
static struct jc_env *
jc_emit_cmp(int arity, int depth, struct jc_env *env, enum node_tag op, struct jc_prim p,
            struct jc_exp *a, struct jc_exp *b, bool *swapped)
{
  struct jc_block *k;
  jc_emit_a(JB_CMP_OP, (int)op)->ty = p.ty;
  *swapped = false;
  if (a->kind == JE_LIT && b->kind != JE_LIT) {
    struct jc_exp *tmp = a;
    a = b;
    b = tmp;
    *swapped = true;
  }
  env = jc_unboxed(arity, depth, env, a, p.ty);
  if (b->kind == JE_LIT && p.ty != JT_DBL && p.ty != JT_FLT && jc_is_addimm(b->bits)) {
    jc_emit(JB_CMP_IMM)->imm = b->bits;
  } else if (jc_is_simple_rhs(env, b)) {
    jc_unboxed_leaf(depth, env, b, JR_T0);
    k = jc_emit(JB_CMP);
    k->ty = p.ty;
    k->b = 1;
  } else if (jc_no_call(env, b)) {
    jc_emit_r(JB_SAVE, JR_T2);
    env = jc_unboxed_sd(arity, depth, env, b, p.ty, 1);
    k = jc_emit_r(JB_CMP, JR_T2);
    k->ty = p.ty;
  } else {
    jc_emit_r(JB_SAVE, JR_R0);
    jc_cg.cpush++;
    env = jc_unboxed(arity, depth, env, b, p.ty);
    jc_cg.cpush--;
    k = jc_emit_r(JB_CMP, JR_R0);
    k->ty = p.ty;
  }
  return env;
}

/* Compile an expression in tail position: its value is the value of the function. */
static void
jc_tail(struct jc_loop *loop, int arity, int depth, struct jc_env *env, struct jc_exp *e)
{
  enum node_tag op;
  struct jc_exp *a, *b;
  struct jc_prim p;
  struct jc_block *k;
  int ty;

  jc_note_depth(depth);
  switch (e->kind) {
  case JE_CASE: {
    struct jc_exp *rfalse, *rtrue;
    if (!e->b && jc_prim2(e->a, &op, &a, &b) && (p = jc_prim(op)).cls == JP_CMP &&
        (rfalse = jc_find_arm(e, 0)) && (rtrue = jc_find_arm(e, 1))) {
      /* A comparison of unboxed values, and a branch. */
      bool swapped;
      env = jc_emit_cmp(arity, depth, env, op, p, a, b, &swapped);
      uint8_t cond = swapped ? jc_flip_cond(p.code) : p.code;
      int cmp_r0 = jc_cg.r0_var;
      int ltrue = jc_fresh_lbl();
      k = jc_emit(JB_BRANCH);
      k->cond = cond;
      k->l1 = ltrue;
      jc_emit_a(JB_ARM_BOOL, 0);
      jc_tail(loop, arity, depth, env, rfalse);
      jc_emit_l(JB_LABEL, ltrue);
      jc_cg.r0_var = cmp_r0;
      jc_emit_a(JB_ARM_BOOL, 1);
      jc_tail(loop, arity, depth, env, rtrue);
      return;
    }
    if (jc_prim2(e->a, &op, &a, &b) && (p = jc_prim(op)).cls == JP_ORD) {
      bool zero_arity = true;
      for (int j = 0; j < e->narms; j++)
        if (e->arms[j].n != 0)
          zero_arity = false;
      struct jc_exp *rlt = jc_find_arm(e, 0);
      struct jc_exp *req = jc_find_arm(e, 1);
      struct jc_exp *rgt = jc_find_arm(e, 2);
      if (zero_arity && e->b) {
        if (!rlt) rlt = e->b;
        if (!req) req = e->b;
        if (!rgt) rgt = e->b;
      }
      if (zero_arity && rlt && req && rgt) {
        /* A 3-way comparison of unboxed integers, and up to two branches. */
        bool swapped;
        env = jc_emit_cmp(arity, depth, env, op, p, a, b, &swapped);
        uint8_t clt = swapped ? p.code2 : p.code;
        uint8_t cgt = swapped ? p.code : p.code2;
        int cmp_r0 = jc_cg.r0_var;
        if (rlt == req && req == rgt) {
          jc_tail(loop, arity, depth, env, rlt);
        } else if (req == rgt) {
          int llt = jc_fresh_lbl();
          k = jc_emit(JB_BRANCH);
          k->cond = clt;
          k->l1 = llt;
          jc_emit_a(JB_ARM_ORD, 2);
          jc_tail(loop, arity, depth, env, rgt);
          jc_emit_l(JB_LABEL, llt);
          jc_cg.r0_var = cmp_r0;
          jc_emit_a(JB_ARM_ORD, 0);
          jc_tail(loop, arity, depth, env, rlt);
        } else if (rlt == req) {
          int lgt = jc_fresh_lbl();
          k = jc_emit(JB_BRANCH);
          k->cond = cgt;
          k->l1 = lgt;
          jc_emit_a(JB_ARM_ORD, 0);
          jc_tail(loop, arity, depth, env, rlt);
          jc_emit_l(JB_LABEL, lgt);
          jc_cg.r0_var = cmp_r0;
          jc_emit_a(JB_ARM_ORD, 2);
          jc_tail(loop, arity, depth, env, rgt);
        } else if (rlt == rgt) {
          int leq = jc_fresh_lbl();
          k = jc_emit(JB_BRANCH);
          k->cond = JC_EQ;
          k->l1 = leq;
          jc_emit_a(JB_ARM_ORD, 0);
          jc_tail(loop, arity, depth, env, rlt);
          jc_emit_l(JB_LABEL, leq);
          jc_cg.r0_var = cmp_r0;
          jc_emit_a(JB_ARM_ORD, 1);
          jc_tail(loop, arity, depth, env, req);
        } else {
          int llt = jc_fresh_lbl();
          int leq = jc_fresh_lbl();
          k = jc_emit(JB_BRANCH);
          k->cond = clt;
          k->l1 = llt;
          k = jc_emit(JB_BRANCH);
          k->cond = JC_EQ;
          k->l1 = leq;
          jc_emit_a(JB_ARM_ORD, 2);
          jc_tail(loop, arity, depth, env, rgt);
          jc_emit_l(JB_LABEL, llt);
          jc_cg.r0_var = cmp_r0;
          jc_emit_a(JB_ARM_ORD, 0);
          jc_tail(loop, arity, depth, env, rlt);
          jc_emit_l(JB_LABEL, leq);
          jc_cg.r0_var = cmp_r0;
          jc_emit_a(JB_ARM_ORD, 1);
          jc_tail(loop, arity, depth, env, req);
        }
        return;
      }
    }
    jc_emit(JB_CASE_SCRUT);
    {
      struct jc_pio_read pr;
      if (jc_match_pio_read(e->a, &pr) && !pr.is_bs) {
        env = jc_emit_pio_read(arity, depth, env, e->a, &pr, JPR_NODE, 0);
        int lslow = jc_fresh_lbl();
        int ldone = jc_fresh_lbl();
        k = jc_emit(JB_EVAL_CONSTR);
        k->l1 = lslow;
        k->l2 = ldone;
        jc_emit_l(JB_LABEL, ldone);
        JC_STUB({
            jc_emit_l(JB_LABEL, lslow);
            struct jc_block *cs = jc_emit(JB_EVAL_CONSTR_SLOW);
            cs->a = depth;
            cs->b = jc_cg.cpush;
            jc_emit_l(JB_JUMP, ldone);
          });
      } else {
        jc_to_r0(arity, depth, env, e->a);
        if (e->a->kind == JE_VAR) {
          int lslow = jc_fresh_lbl();
          int ldone = jc_fresh_lbl();
          k = jc_emit(JB_EVAL_CONSTR);
          k->l1 = lslow;
          k->l2 = ldone;
          jc_emit_l(JB_LABEL, ldone);
          JC_STUB({
              jc_emit_l(JB_LABEL, lslow);
              struct jc_block *cs = jc_emit(JB_EVAL_CONSTR_SLOW);
              cs->a = depth;
              cs->b = jc_cg.cpush;
              jc_emit_l(JB_JUMP, ldone);
            });
          env = jc_mark_evaluated(e->a->var, env);
        } else {
          k = jc_emit(JB_EVAL);
          k->a = depth;
          k->b = jc_cg.cpush;
        }
      }
    }
    /* Fast path for list case (C_0_0 and C_1_2, no default): bit 1 of R0
     * distinguishes [] (virtual, bit 1 == 1) from (:) (compact ptr, bit 1 == 0). */
    if (!e->b && e->narms == 2 &&
        ((e->arms[0].k == 0 && e->arms[0].n == 0 && e->arms[1].k == 1 && e->arms[1].n == 2) ||
         (e->arms[1].k == 0 && e->arms[1].n == 0 && e->arms[0].k == 1 && e->arms[0].n == 2))) {
      struct jc_arm *anil = e->arms[0].n == 0 ? &e->arms[0] : &e->arms[1];
      struct jc_arm *acons = e->arms[0].n == 2 ? &e->arms[0] : &e->arms[1];
      int lcons = jc_fresh_lbl();
      jc_emit_l(JB_BRANCH_COMPACT, lcons);
      k = jc_emit_a(JB_ARM, anil->k);
      k->b = 0;
      k->vars = anil->vars;
      jc_tail(loop, arity, depth, env, anil->rhs);
      jc_emit_l(JB_LABEL, lcons);
      k = jc_emit_a(JB_ARM, acons->k);
      k->b = 2;
      k->vars = acons->vars;
      jc_note_depth(depth + 2);
      jc_emit_a(JB_UNPACK_COMPACT2, 1);
      struct jc_env *aenv = jc_bind(env, acons->vars[1], JN_DIRECT, depth, false);
      aenv = jc_bind(aenv, acons->vars[0], JN_DIRECT, depth + 1, false);
      jc_tail(loop, arity, depth + 2, aenv, acons->rhs);
      return;
    }
    bool has_compact = e->b != 0;
    for (int j = 0; j < e->narms; j++)
      if (e->arms[j].n == 2 && e->arms[j].k <= 1)
        has_compact = true;
    /* Without a default the arms cover all the constructors,
     * so the last arm needs no test: it is what is left. */
    int ntested = !e->b && e->narms > 0 ? e->narms - 1 : e->narms;
    if (has_compact) {
      if (ntested > 0 || e->b)
        jc_emit(JB_CASE_TAG_COMPACT)->b = e->b != 0;
    } else {
      if (ntested > 0)
        jc_emit(JB_CASE_TAG);
      if (e->b)
        jc_emit(JB_CASE_NFIELDS);
    }
    int lbl0 = jc_cg.next_lbl;
    jc_cg.next_lbl += ntested;
    for (int j = 0; j < ntested; j++)
      jc_emit_a(JB_CASE_MATCH, e->arms[j].k)->l1 = lbl0 + j;
    if (e->b) {
      jc_emit(JB_CASE_DEFAULT);
      jc_tail(loop, arity, depth, env, e->b);
    } else if (e->narms == 0) {
      jc_emit_a(JB_TAIL_JUMP, JH_TOP); /* no alternatives, cannot happen */
    }
    for (int jj = 0; jj < e->narms; jj++) {
      /* The arm that is not tested, and then the tested ones. */
      int j = ntested < e->narms ? (jj == 0 ? ntested : jj - 1) : jj;
      struct jc_arm *arm = &e->arms[j];
      if (j < ntested)
        jc_emit_l(JB_LABEL, lbl0 + j);
      k = jc_emit_a(JB_ARM, arm->k);
      k->b = arm->n;
      k->vars = arm->vars;
      struct jc_env *aenv = env;
      if (arm->n == 2 && arm->k <= 1) {
        jc_note_depth(depth + 2);
        jc_emit_a(JB_UNPACK_COMPACT2, arm->k);
        aenv = jc_bind(aenv, arm->vars[1], JN_DIRECT, depth, false);
        aenv = jc_bind(aenv, arm->vars[0], JN_DIRECT, depth + 1, false);
      } else {
        /* The evaluation has pushed the fields: the spine of the constructor. */
        for (int i = arm->n; i-- > 0; )
          aenv = jc_bind(aenv, arm->vars[i], JN_SLOT, depth + arm->n - 1 - i, false);
      }
      jc_tail(loop, arity, depth + arm->n, aenv, arm->rhs);
    }
    return;
  }

  case JE_LET1:
    if (jc_is_join_let(e)) {
      int ljoin = jc_fresh_lbl();
      struct jc_env *jenv = jc_bind_join(env, e->var, depth, ljoin);
      jc_tail(loop, arity, depth, jenv, e->b);
      jc_emit_l(JB_LABEL, ljoin);
      jc_tail(loop, arity, depth, env, e->a);
      return;
    }
    if (jc_unboxed_ty(env, e->a, &ty) && jc_strict_in(env, e->var, e->b)) {
      /* If e->a is a literal or an integer identity op on a variable/literal,
       * reuse the already-boxed scalar node instead of unboxing and allocating
       * a fresh boxed cell. */
      struct jc_exp *inner = e->a;
      int id_ty = ty;
      if (jc_arith_identity(e->a, &inner, &id_ty) && inner->kind == JE_VAR) {
        struct jc_env *v = jc_lookup(env, inner->var);
        if (v && v->kind != JN_REF) {
          if (!v->ev) {
            static const int ops[3] = {
              [JN_PARAM]  = JB_EVAL_UNBOX_ARG,
              [JN_SLOT]   = JB_EVAL_UNBOX_SLOT,
              [JN_DIRECT] = JB_EVAL_UNBOX_DIRECT,
            };
            k = jc_emit_a(ops[v->kind], v->kind == JN_PARAM ? depth + v->ix : depth - 1 - v->ix);
            k->b = v->ix;
            k->ty = (uint8_t)id_ty;
            k->l1 = 1;          /* evaluate & update only; keep boxed node */
            k->l2 = depth;
            k->l3 = jc_cg.cpush;
            k->var = inner->var;
            env = jc_mark_evaluated(inner->var, env);
          } else if (jc_cg.r0_var == inner->var) {
            jc_cg.r0_var = e->var;
          }
          jc_tail(loop, arity, depth, jc_bind(env, e->var, v->kind, v->ix, true), e->b);
          return;
        }
      }
      if (inner->kind == JE_LIT) {
        jc_emit(JB_LET1)->var = e->var;
        jc_load_leaf_to(JR_R0, depth, env, inner);
        jc_emit_r(JB_PUSH, JR_R0);
        jc_tail(loop, arity, depth + 1, jc_bind(env, e->var, JN_DIRECT, depth, true), e->b);
        return;
      }
      /* The body evaluates the variable, so its value can be computed now. */
      k = jc_emit(JB_LET1_STRICT);
      k->ty = (uint8_t)ty;
      k->var = e->var;
      env = jc_unboxed(arity, depth, env, e->a, ty);
      jc_box_r0(ty);
      jc_cg.r0_var = e->var;
      jc_tail(loop, arity, depth + 1, jc_bind(env, e->var, JN_DIRECT, depth, true), e->b);
    } else {
      struct jc_pio_read pr;
      if (jc_match_pio_read(e->a, &pr) && !pr.is_bs && jc_strict_in(env, e->var, e->b)) {
        jc_emit(JB_LET1)->var = e->var;
        env = jc_emit_pio_read(arity, depth, env, e->a, &pr, JPR_NODE, 0);
        jc_emit_r(JB_PUSH, JR_R0);
        jc_tail(loop, arity, depth + 1, jc_bind(env, e->var, JN_DIRECT, depth, false), e->b);
      } else {
        jc_emit(JB_LET1)->var = e->var;
        jc_to_r0(arity, depth, env, e->a);
        jc_emit_r(JB_PUSH, JR_R0);
        jc_tail(loop, arity, depth + 1, jc_bind(env, e->var, JN_DIRECT, depth, jc_is_whnf(e->a)), e->b);
      }
    }
    return;

  case JE_APP: {
    if (jc_prim2(e, &op, &a, &b) && op == T_SEQ) {
      env = jc_seq_arg(arity, depth, env, a);
      jc_tail(loop, arity, depth, env, b);
      return;
    }
    struct jc_arr_io am;
    if (jc_match_arr_io(e, &am)) {
      if (am.is_bs) {
        int shift, mem_imm, val_ty;
        jc_bs_kind_info(am.bs_kind, &shift, &mem_imm, &val_ty);
        if (am.is_write) {
          env = jc_unboxed(arity, depth, env, am.val, val_ty);
          jc_emit_r(JB_SAVE, JR_R0);
          jc_cg.cpush++;
        }
        env = jc_unboxed(arity, depth, env, am.idx, JT_INT);
        int idx_save_reg = (am.arr->kind == JE_VAR && jc_is_evaluated(env, am.arr->var)) ? JR_T2 : JR_R0;
        jc_emit_r(JB_SAVE, idx_save_reg);
        if (idx_save_reg == JR_R0)
          jc_cg.cpush++;
        env = jc_unboxed_sd(arity, depth, env, am.arr, JT_FORPTR, idx_save_reg == JR_T2 ? 1 : 0);
        if (idx_save_reg == JR_R0)
          jc_cg.cpush--;
        if (am.is_write)
          jc_cg.cpush--;
        k = jc_emit(am.is_write ? JB_BS_WRITE : JB_BS_READ);
        k->reg = (uint8_t)idx_save_reg;
        k->a = am.bs_kind;
        jc_cg.r0_var = JC_NOVAR;
#if WANT_BOUNDSCHECK
        int lerr = jc_fresh_lbl();
        k->l1 = lerr;
        struct jc_exp *err_e;
        if (am.is_write) {
          struct jc_exp *eas[5] = { am.kind_exp, am.arr, am.idx, am.val, am.world };
          err_e = jc_apps(am.head, eas, 5);
        } else {
          struct jc_exp *eas[4] = { am.kind_exp, am.arr, am.idx, am.world };
          err_e = jc_apps(am.head, eas, 4);
        }
        JC_STUB({
            jc_emit_l(JB_LABEL, lerr);
            jc_tail_app(arity, depth, env, err_e, JTK_TOP, 0, 0, NIL_NODEPTR);
          });
#endif
        if (!am.is_write) {
          jc_box_r0(val_ty);
          jc_note_depth(depth + 1);
        }
      } else {
        int depth_op = depth;
        if (am.is_write) {
          jc_to_r0(arity, depth, env, am.val);
          jc_emit_r(JB_PUSH, JR_R0);
          jc_note_depth(depth + 1);
          jc_cg.r0_var = JC_NOVAR;
          depth_op = depth + 1;
        }
        env = jc_unboxed(arity, depth_op, env, am.idx, JT_INT);
        int idx_save_reg = (am.arr->kind == JE_VAR && jc_is_evaluated(env, am.arr->var)) ? JR_T2 : JR_R0;
        jc_emit_r(JB_SAVE, idx_save_reg);
        if (idx_save_reg == JR_R0)
          jc_cg.cpush++;
        env = jc_unboxed_sd(arity, depth_op, env, am.arr, JT_ARR, idx_save_reg == JR_T2 ? 1 : 0);
        if (idx_save_reg == JR_R0)
          jc_cg.cpush--;
        k = jc_emit(am.is_write ? JB_ARR_WRITE : JB_ARR_READ);
        k->reg = (uint8_t)idx_save_reg;
        jc_cg.r0_var = JC_NOVAR;
        if (!am.is_write)
          jc_note_depth(depth + 1);
#if WANT_BOUNDSCHECK
        int lerr = jc_fresh_lbl();
        k->l1 = lerr;
        struct jc_exp *err_e;
        if (am.is_write) {
          struct jc_exp *eas[4] = { am.arr, am.idx, am.val, am.world };
          err_e = jc_apps(am.head, eas, 4);
        } else {
          struct jc_exp *eas[3] = { am.arr, am.idx, am.world };
          err_e = jc_apps(am.head, eas, 3);
        }
        JC_STUB({
            jc_emit_l(JB_LABEL, lerr);
            jc_tail_app(arity, depth, env, err_e, JTK_TOP, 0, 0, NIL_NODEPTR);
          });
#endif
      }
      int depth_next = am.is_write ? depth : depth + 1;
      struct jc_env *env_next = env;
      struct jc_exp *res_exp;
      if (am.is_write) {
        res_exp = jc_leaf(combUnit);
      } else {
        int rv = am.nlams >= 1 ? am.res_var : jc_fresh(1);
        env_next = jc_bind(env_next, rv, JN_DIRECT, depth, am.is_bs);
        if (am.is_bs && (am.nlams != 2 || am.res_var != am.w_var))
          jc_cg.r0_var = rv;
        res_exp = jc_var(rv);
      }
      if (am.nlams == 2) {
        struct jc_exp *body = am.body;
        if (am.is_write && am.res_var != am.w_var)
          body = jc_subst(am.res_var, res_exp, body);
        if (jc_is_atom(am.world) &&
            (am.is_write || am.world->kind != JE_VAR || am.world->var != am.res_var)) {
          body = jc_subst(am.w_var, am.world, body);
          jc_tail(loop, arity, depth_next, env_next, body);
        } else {
          jc_to_r0(arity, depth_next, env, am.world);
          jc_emit_r(JB_PUSH, JR_R0);
          jc_note_depth(depth_next + 1);
          jc_cg.r0_var = JC_NOVAR;
          env_next = jc_bind(env_next, am.w_var, JN_DIRECT, depth_next, false);
          jc_tail(loop, arity, depth_next + 1, env_next, body);
        }
      } else if (am.nlams == 1) {
        struct jc_exp *body = am.body;
        if (am.is_write)
          body = jc_subst(am.res_var, res_exp, body);
        jc_tail(loop, arity, depth_next, env_next, jc_app(body, am.world));
      } else {
        jc_tail(loop, arity, depth_next, env_next, jc_app(jc_app(am.cont, res_exp), am.world));
      }
      return;
    }
    if (jc_prim2(e, &op, &a, &b) && (p = jc_prim(op)).cls == JP_ORD) {
      bool swapped;
      (void)jc_emit_cmp(arity, depth, env, op, p, a, b, &swapped);
      uint8_t clt = swapped ? p.code2 : p.code;
      int llt = jc_fresh_lbl(), leq = jc_fresh_lbl(), ldone = jc_fresh_lbl();
      k = jc_emit(JB_BRANCH);
      k->cond = clt;
      k->l1 = llt;
      k = jc_emit(JB_BRANCH);
      k->cond = JC_EQ;
      k->l1 = leq;
      jc_emit_r(JB_LOAD_CON, JR_R0)->imm = combGT.node_bits;
      jc_emit_l(JB_JUMP, ldone);
      jc_emit_l(JB_LABEL, llt);
      jc_emit_r(JB_LOAD_CON, JR_R0)->imm = combLT.node_bits;
      jc_emit_l(JB_JUMP, ldone);
      jc_emit_l(JB_LABEL, leq);
      jc_emit_r(JB_LOAD_CON, JR_R0)->imm = combEQ.node_bits;
      jc_emit_l(JB_LABEL, ldone);
      jc_emit_a(JB_SETIND_REDEX, depth + arity);
      jc_emit_a(JB_TAIL_JUMP, JH_RET);
      return;
    }
    if (jc_unboxed_ty(env, e, &ty)) {
      /* Return arithmetic: overwrite the redex with the value node. */
      (void)jc_unboxed(arity, depth, env, e, ty);
      k = jc_emit_a(JB_RETURN_VALUE, depth + arity);
      k->ty = (uint8_t)ty;
      jc_emit_a(JB_TAIL_JUMP, JH_RET);
      return;
    }
    {
      struct jc_pio_read pr;
      if (jc_match_pio_read(e, &pr) && !pr.is_bs) {
        (void)jc_emit_pio_read(arity, depth, env, e, &pr, JPR_TAIL, 0);
        return;
      }
    }
    int n;
    struct jc_exp *h = jc_head(e, &n);
    struct jc_env *s;
    if (loop && h->kind == JE_VAR && h->var == loop->self && n == loop->arity &&
        (s = jc_lookup(env, loop->self)) && s->kind == JN_DIRECT && s->ix == 1 && s->ev) {
      /* A tail call of the function itself: a jump to the start of the loop. */
      struct jc_exp **as = jc_args(e, n, 0);
      jc_emit(JB_SELF_TAIL_CALL)->var = loop->self;
      jc_note_depth(depth + n);
      /* Build all the new arguments on the stack, then move them to the parameters. */
      for (int i = 0; i < n; i++) {
        jc_to_r0(arity, depth + i, env, as[i]);
        jc_emit_r(JB_PUSH, JR_R0);
      }
      jc_emit_a(JB_MOVE_ARGS, n)->b = depth;
      jc_emit_l(JB_JUMP, loop->label);
      return;
    }
    int entry_arity = loop ? loop->arity : arity;
    if (h->kind == JE_CON) {
      int ck, cn;
      struct jc_exp *c0, *c1;
      if (jc_is_compact2(e, &ck, &c0, &c1)) {
        jc_tail_compact2(arity, depth, env, ck, c0, c1);
        return;
      }
      get_CON_info(h->node, &ck, &cn);
      if (cn == 2 && ck <= 1) {
        /* Partial application of C_0_2 / C_1_2: jump to JH_TOP so L_op_V_CONSTR
         * compacts it if the caller already has the remaining argument(s) on stack. */
        jc_tail_app(arity, depth, env, e, JTK_TOP, 0, 0, NIL_NODEPTR);
        return;
      }
      jc_note_depth(n - entry_arity - jc_cg.depth_base);
      jc_tail_app(arity, depth, env, e, JTK_CON, h, n, NIL_NODEPTR);
      return;
    }
    if (h->kind == JE_VAR) {
      struct jc_env *ve = jc_lookup(env, h->var);
      if (ve && ve->kind == JN_REF && !is_VIRT(ve->ref) &&
          FUN(ve->ref).node_bits == MK_DATA_TAG(D_JIT) && JIT(ve->ref)->jd_arity > 0) {
        jc_note_depth(n - entry_arity - jc_cg.depth_base);
        jc_tail_app(arity, depth, env, e, JTK_JIT, h, n, ve->ref);
        return;
      }
    }
    if (n >= 2 && (h->kind == JE_VAR || (h->kind == JE_PRIM && jc_spine_plain(env, e)))) {
      jc_note_depth(n - entry_arity - jc_cg.depth_base);
      jc_tail_app(arity, depth, env, e, JTK_UNWIND, h, n, NIL_NODEPTR);
      return;
    }
    jc_tail_app(arity, depth, env, e, JTK_TOP, 0, 0, NIL_NODEPTR);
    return;
  }

  case JE_CON: {
    int ck, cn;
    get_CON_info(e->node, &ck, &cn);
    jc_load_leaf_to(JR_R0, depth, env, e);
    jc_emit_a(JB_SETIND_REDEX, depth + arity);
    jc_emit_a(JB_TAIL_JUMP, (cn == 2 && ck <= 1) ? JH_TOP : JH_RET);
    return;
  }

  case JE_LIT:
    jc_unboxed_leaf(depth, env, e, JR_R0);
    k = jc_emit_a(JB_RETURN_VALUE, depth + arity);
    k->ty = e->ty;
    jc_emit_a(JB_TAIL_JUMP, JH_RET);
    return;

  case JE_VAR: {
    struct jc_env *v = jc_lookup(env, e->var);
    if (v && v->kind == JN_JOIN) {
      if (depth > v->ix)
        jc_emit_a(JB_DROP, depth - v->ix);
      jc_emit_l(JB_JUMP, v->lbl);
      return;
    }
    jc_to_r0(arity, depth, env, e);
    jc_emit_a(JB_SETIND_REDEX, depth + arity);
    jc_emit_a(JB_TAIL_JUMP, JH_TOP);
    return;
  }

  default:
    jc_to_r0(arity, depth, env, e);
    jc_emit_a(JB_SETIND_REDEX, depth + arity);
    jc_emit_a(JB_TAIL_JUMP, JH_TOP);
    return;
  }
}

/*****************************************************************************/
/* Expanding the blocks to instructions. */

static struct jc_insn *jc_insns;
static int jc_ninsns, jc_maxinsns;

static struct jc_insn *
jc_insn(int op)
{
  if (jc_ninsns >= jc_maxinsns) {
    int max = jc_maxinsns ? 2 * jc_maxinsns : 256;
    struct jc_insn *is = jc_alloc((size_t)max * sizeof(struct jc_insn));
    if (jc_ninsns)
      memcpy(is, jc_insns, (size_t)jc_ninsns * sizeof(struct jc_insn));
    jc_insns = is;
    jc_maxinsns = max;
  }
  struct jc_insn *i = &jc_insns[jc_ninsns++];
  memset(i, 0, sizeof *i);
  i->op = (uint8_t)op;
  i->cmt = "";
  return i;
}

static void
jc_i(int op, int a, int b, int c, int imm)
{
  struct jc_insn *i = jc_insn(op);
  i->a = (uint8_t)a;
  i->b = (uint8_t)b;
  i->c = (uint8_t)c;
  i->imm = imm;
}

#if !defined(__x86_64__)
static void
jc_i4(int op, int a, int b, int c, int d)
{
  struct jc_insn *i = jc_insn(op);
  i->a = (uint8_t)a;
  i->b = (uint8_t)b;
  i->c = (uint8_t)c;
  i->d = (uint8_t)d;
}
#endif

static void
jc_i2imm(int op, int a, int b, int imm, int imm2)
{
  struct jc_insn *i = jc_insn(op);
  i->a = (uint8_t)a;
  i->b = (uint8_t)b;
  i->imm = imm;
  i->imm2 = imm2;
}

static void
jc_if(int op, int ty, int a, int b, int c)
{
  struct jc_insn *i = jc_insn(op);
  i->ty = (uint8_t)ty;
  i->a = (uint8_t)a;
  i->b = (uint8_t)b;
  i->c = (uint8_t)c;
}

static void
jc_li(int r, uint64_t v, const char *cmt)
{
  struct jc_insn *i = jc_insn(JI_LI);
  i->a = (uint8_t)r;
  i->imm64 = v;
  i->cmt = cmt;
}

#define I_LABEL(l)           jc_i(JI_LABEL, 0, 0, 0, (l))
#define I_B(l)               jc_i(JI_B, 0, 0, 0, (l))
#define I_BCOND(cc, l)       jc_i(JI_BCOND, (cc), 0, 0, (l))
#define I_MOV(rd, rm)        jc_i(JI_MOV, (rd), (rm), 0, 0)
#define I_OP3(op, rd, rn, rm) jc_i((op), (rd), (rn), (rm), 0)
#define I_OP2(op, rd, rm)    jc_i((op), (rd), (rm), 0, 0)
#define I_ADDI(rd, rn, imm)  jc_i(JI_ADDI, (rd), (rn), 0, (imm))
#define I_CMP(rn, rm)        jc_i(JI_CMP, (rn), (rm), 0, 0)
#define I_CMPI(rn, imm)      jc_i(JI_CMPI, (rn), 0, 0, (imm))
#define I_LOAD(rt, rn, off)  jc_i(JI_LOAD, (rt), (rn), 0, (off))
#define I_STORE(rt, rn, off) jc_i(JI_STORE, (rt), (rn), 0, (off))
#define I_PUSH(rt)           jc_i(JI_PUSH, (rt), 0, 0, 0)
#define I_POP(rt)            jc_i(JI_POP, (rt), 0, 0, 0)
#define I_CPUSH(rt)          jc_i(JI_CPUSH, (rt), 0, 0, 0)
#define I_CPOP(rt)           jc_i(JI_CPOP, (rt), 0, 0, 0)
#define WORD                 ((int)sizeof(NODEPTR))     /* a stack entry */
#define CELL                 ((int)NODE_SIZE)
#define ARG_OFF              ((int)offsetof(struct node, uarg))

/* Call, or jump to, a runtime helper. */
static void
jc_x_call(int h)
{
  struct jc_insn *i = jc_insn(JI_CALL_ABS);
  i->imm64 = (uint64_t)(uintptr_t)evala_jit_helpers[h];
  i->cmt = jc_hname[h];
}

/* Call L_jit_evala (which pushes a 48-byte struct jit_frame and branches into
 * L_evala_top), record the resched() checkpoint site, and emit the epilogue
 * that pops the remaining 32 bytes and unlinks jit_frame_top. */
static void
jc_x_jit_evala(int resume_insn, int depth, int cpush, int flags)
{
#if defined(__x86_64__)
  /* Reserve +16..+47 on C stack before call (which pushes jf_ret_pc at +8;
   * L_jit_evala then pushes jf_saved_rstk at +0, keeping rsp 16-byte aligned). */
  jc_i(JI_CSUB, 0, 0, 0, 32);
#endif
  jc_x_call(JH_JIT_EVALA);
  jc_add_site(resume_insn, jc_ninsns, depth, cpush, flags);
  jc_i(JI_UNLINK_JF, 0, 0, 0, 0);
}

static void
jc_x_jump(int h)
{
  struct jc_insn *i = jc_insn(JI_JMP_ABS);
  i->imm64 = (uint64_t)(uintptr_t)evala_jit_helpers[h];
  i->cmt = jc_hname[h];
}

/* R1 := a new cell. */
static void
jc_x_alloc1(struct jc_block *b)
{
  I_CMP(JR_BUMP, JR_BEND);
  I_BCOND(JC_EQ, b->l1);
  I_MOV(JR_R1, JR_BUMP);
  I_ADDI(JR_BUMP, JR_BUMP, CELL);
  I_LABEL(b->l2);
}

/* Store the unboxed value in R0, of type ty, as a value node at off(rb).
 * An Int has its tag in a register, the others use T2. */
static void
jc_x_store_value(int ty, int rb, int off)
{
  static const char *const names[] = { "D_INT", "D_INT64", "D_DBL", "D_FLT", "D_PTR", "D_ARR", "D_FORPTR", "D_FUNPTR" };
  if (ty == JT_INT) {
    I_STORE(JR_DINT, rb, off);
  } else {
    jc_li(JR_T2, MK_DATA_TAG(jc_tytag[ty]), names[ty]);
    I_STORE(JR_T2, rb, off);
  }
  I_STORE(JR_R0, rb, off + ARG_OFF);
}

/* Overwrite the redex at stk[redex_off] with AP(T_RAISE, rts_exn_int(exn)).
 * Clobbers JR_T0, JR_T1, JR_T2.  Used to blackhole a self-loop redex on entry
 * so it drops its initial arguments, and to update the redex before a direct
 * JH_DIV0 / JH_OVF raise in case a shared redex is caught and re-evaluated. */
static void
jc_x_set_redex_raise(int redex_off, enum rts_exn exn, const char *cmt)
{
  I_LOAD(JR_T0, JR_STK, redex_off * WORD);
  jc_li(JR_T1, mk_TAG(T_RAISE).node_bits, "raise");
  jc_li(JR_T2, rts_exn_int(jc_eng, exn).node_bits, cmt);
  I_STORE(JR_T1, JR_T0, 0);
  I_STORE(JR_T2, JR_T0, ARG_OFF);
}

/* Fast WHNF check on JR_R0 (clobbers JR_T1 only), branching to ldone if JR_R0
 * is already in WHNF and to lslow (or falling through) otherwise:
 *   - is_VIRT(R0) (bit 1 set): virtual tag (C_k_n, T_*; all arity >= 1) -> ldone
 *   - (FUN(R0) & 1) == 0: AP node -> lslow
 *   - FUN(R0) > MK_DATA_TAG(D_JIT): compact C_0_2 / C_1_2 -> ldone
 *   - FUN(R0) in [MK_DATA_TAG(D_INT) .. MK_DATA_TAG(D_WEAK)]: value node -> ldone
 *   - otherwise (D_IND, D_IO_CCALL, D_BADDYN, D_TICK, D_JIT): -> lslow */
static void
jc_x_whnf_check(int lslow, int ldone)
{
  _Static_assert(D_INT == D_IND + 1 && D_WEAK + 1 == D_IO_CCALL &&
                 D_IO_CCALL < D_JIT, "D_INT..D_WEAK contiguous WHNF data tags");
  jc_i2imm(JI_TBNZW, JR_R0, 0, ldone, 1);
  I_LOAD(JR_T1, JR_R0, 0);
  jc_i2imm(JI_TBZW, JR_T1, 0, lslow, 0);
  I_CMPI(JR_T1, (int)MK_DATA_TAG(D_JIT));
  I_BCOND(JC_HI, ldone);
  jc_i(JI_SUBI, JR_T1, JR_T1, 0, (int)MK_DATA_TAG(D_INT));
  I_CMPI(JR_T1, (int)(MK_DATA_TAG(D_WEAK) - MK_DATA_TAG(D_INT)));
  I_BCOND(JC_LS, ldone);
}

static void
jc_expand(struct jc_block *b)
{
  int a = b->a;
  int ty = b->ty;
  struct jc_prim p;

  switch (b->op) {
  case JB_LABEL:
    I_LABEL(b->l1);
    break;
  case JB_JUMP:
    I_B(b->l1);
    break;
  case JB_DROP:
    if (a * WORD < 4096) {
      I_ADDI(JR_STK, JR_STK, a * WORD);
    } else {
      jc_li(JR_T0, (uint64_t)a * WORD, "");
      I_OP3(JI_ADD, JR_STK, JR_STK, JR_T0);
    }
    break;
  case JB_BRANCH:
    I_BCOND(b->cond, b->l1);
    break;
  case JB_TAIL_JUMP:
    if (a == JH_RET) {
      jc_i(JI_CPOP2, JR_BASE, JR_LR, 0, 0);
      jc_i(JI_RET, 0, 0, 0, 0);
    } else {
      jc_x_jump(a);
    }
    break;
  case JB_EVAL: {
    int r_insn = jc_ninsns;
    jc_x_jit_evala(r_insn, b->a, b->b, 0);
    break;
  }
  case JB_EVAL_CONSTR: {
    int lloop = jc_fresh_lbl();
    int lpush = jc_fresh_lbl();
    int lvirt = jc_fresh_lbl();
    int lind = jc_fresh_lbl();
    I_MOV(JR_T0, JR_R0);
    I_MOV(JR_T1, JR_STK);
    jc_i2imm(JI_TBNZW, JR_R0, 0, lvirt, 1);
    /* Top-level real pointer: fast-check compact C_0_2 / C_1_2 before loop. */
    I_LOAD(JR_T2, JR_R0, 0);
    jc_i2imm(JI_TBZW, JR_T2, 0, lpush, 0);   /* real AP -> push and unwind */
    I_CMPI(JR_T2, (int)MK_DATA_TAG(D_JIT));
    I_BCOND(JC_HI, b->l2);                   /* compact C_0_2 / C_1_2 -> done! */
    I_B(lind);
    I_LABEL(lloop);
    I_LOAD(JR_T2, JR_R0, 0);
    jc_i2imm(JI_TBNZW, JR_T2, 0, lind, 0);
    I_LABEL(lpush);
    I_CMP(JR_STK, JR_LIMIT);
    I_BCOND(JC_LS, b->l1);
    I_PUSH(JR_R0);
    I_MOV(JR_R0, JR_T2);
    jc_i2imm(JI_TBZW, JR_T2, 0, lloop, 1);
    I_LABEL(lvirt);
    jc_i(JI_ANDIW_BITS, JR_T2, JR_R0, 0, PTR_TAG_BITS + PTR_TAG_TAG_BITS);
    jc_i(JI_CMPIW, JR_T2, 0, 0, (int)MK_TAG(V_CONSTR));
    I_BCOND(JC_NE, b->l1);
    /* Uncompacted C_0_2 / C_1_2 AP spine -> slow path compacts it in place. */
    jc_i(JI_SHRIW, JR_T2, JR_R0, 0, 14);
    jc_i(JI_CMPIW, JR_T2, 0, 0, 0x800);
    I_BCOND(JC_NE, b->l2);
    I_B(b->l1);
    I_LABEL(lind);
    I_CMP(JR_T2, JR_DIND);
    I_BCOND(JC_NE, b->l1);
    I_LOAD(JR_R0, JR_R0, ARG_OFF);
    jc_i2imm(JI_TBNZW, JR_R0, 0, lvirt, 1);
    I_LOAD(JR_T2, JR_R0, 0);
    jc_i2imm(JI_TBZW, JR_T2, 0, lpush, 0);   /* real AP -> push and continue */
    I_CMP(JR_STK, JR_T1);
    I_BCOND(JC_NE, b->l1);
    I_CMPI(JR_T2, (int)MK_DATA_TAG(D_JIT));
    I_BCOND(JC_HI, b->l2);                   /* D_IND -> compact C_0_2 / C_1_2 */
    I_B(b->l1);                              /* 2nd data/D_IND -> slow (prevents cycles) */
    break;
  }
  case JB_EVAL_CONSTR_SLOW: {
    I_MOV(JR_R0, JR_T0);
    I_MOV(JR_STK, JR_T1);
    int r_insn = jc_ninsns;
    jc_x_jit_evala(r_insn, b->a, b->b, 0);
    break;
  }

  case JB_CHECK_STACK:
    /* The code pushes on the stack without checking for overflow, so check
     * that there is room for all the pushes on entry. */
    if (a * WORD < 4096) {
      jc_i(JI_SUBI, JR_T0, JR_STK, 0, a * WORD);
    } else {
      jc_li(JR_T1, (uint64_t)a * WORD, "");
      I_OP3(JI_SUB, JR_T0, JR_STK, JR_T1);
    }
    I_CMP(JR_T0, JR_LIMIT);
    I_BCOND(JC_LO, b->l1);
    break;
  case JB_CHECK_ARITY:
#if defined(__x86_64__)
    I_ADDI(JR_T0, JR_STK, a * WORD);
    I_CMP(JR_BASE, JR_T0);
    I_BCOND(JC_LO, b->l1);
#else
    I_OP3(JI_SUB, JR_T0, JR_BASE, JR_STK);
    I_CMPI(JR_T0, a * WORD);
    I_BCOND(JC_LT, b->l1);
#endif
    break;
  case JB_PUSH_SELF_ENTRY:
    I_PUSH(JR_R0);
    break;
  case JB_SELF_LOOP_PROLOGUE:
    I_PUSH(JR_R0);
    for (int i = 0; i < a; i++) {
      I_LOAD(JR_T0, JR_STK, (1 + 2 * i) * WORD);
      I_LOAD(JR_T0, JR_T0, ARG_OFF);
      I_PUSH(JR_T0);
    }
    if (a > 1) {
      /* Stack top->bottom: a_{arity-1}..a_0, self, AP_0..AP_{arity-2}, redex.
       * Shift (a_{arity-1}..a_0, self) down by (arity - 1) slots over AP_0..AP_{arity-2}. */
      for (int k = 0; k <= a; k++) {
        I_LOAD(JR_T0, JR_STK, (a - k) * WORD);
        I_STORE(JR_T0, JR_STK, (2 * a - 1 - k) * WORD);
      }
      I_ADDI(JR_STK, JR_STK, (a - 1) * WORD);
    }
    /* Blackhole the redex (stk[a + 1]) so it does not retain the initial
     * arguments across the loop (e.g. the head of a list consumed by foldl').
     * Use AP(T_RAISE, exn_nontermination) rather than D_IND (which GC indir()
     * would bypass) or AP(I, redex) (which T_I would turn into a D_IND cycle).
     * Normal exit, resched() checkpointing, and exception/rnf unwinding all
     * overwrite redex before it can be re-entered. */
    jc_x_set_redex_raise(a + 1, exn_nontermination, "exn_nonterm");
    break;
  case JB_SLICE_CHECK:
    jc_i(JI_SUBSIW, JR_SLICE, JR_SLICE, 0, 1);
    I_BCOND(JC_LE, b->l1);
    break;
  case JB_JIT_YIELD: {
    int r_insn = jc_ninsns;
    jc_x_call(JH_JIT_YIELD_LOOP);
    jc_add_site(r_insn, jc_ninsns, a, 0, JSF_YIELD);
    break;
  }
  case JB_FORWARD:
    if (b->a)
      I_LOAD(JR_R1, JR_R0, ARG_OFF);
    I_LOAD(JR_R0, JR_R1, (int)offsetof(struct jit_desc, jd_refs));
    if (b->a) {
      I_LOAD(JR_R1, JR_R0, ARG_OFF);
      I_LOAD(JR_R2, JR_R1, (int)offsetof(struct jit_desc, jd_code));
      jc_i(JI_BR, JR_R2, 0, 0, 0);
    }
    break;

  case JB_LOAD_DIRECT:
    I_LOAD(b->reg, JR_STK, a * WORD);
    break;
  case JB_LOAD_SLOT:
  case JB_LOAD_ARG:
    I_LOAD(b->reg, JR_STK, a * WORD);
    I_LOAD(b->reg, b->reg, ARG_OFF);
    break;
  case JB_LOAD_REF:
    I_LOAD(b->reg, JR_STK, a * WORD);
    I_LOAD(b->reg, b->reg, ARG_OFF);    /* the struct jit_desc */
    I_LOAD(b->reg, b->reg, (int)offsetof(struct jit_desc, jd_refs) + b->b * WORD);
    break;
  case JB_LOAD_CON:
  case JB_LOAD_PRIM:
    jc_li(b->reg, b->imm, "");
    break;

  case JB_PUSH:
    I_PUSH(b->reg);
    break;
  case JB_POP:
    jc_i(JI_POP, b->reg, 0, 0, 0);
    break;
  case JB_PUSH_CON:
  case JB_PUSH_PRIM:
    jc_li(JR_T0, b->imm, "");
    I_PUSH(JR_T0);
    break;
  case JB_MKAP:
    jc_x_alloc1(b);
    jc_i(JI_POP2, JR_T1, JR_T0, 0, 0);
    I_STORE(JR_T0, JR_R1, 0);
    I_STORE(JR_T1, JR_R1, ARG_OFF);
    I_PUSH(JR_R1);
    break;
  case JB_MKCOMPACT2:
    jc_x_alloc1(b);
    jc_i(JI_POP2, JR_T1, JR_T0, 0, 0);
    jc_i(JI_ORI1, JR_T0, JR_T0, 0, 0);
    if (a)
      jc_i(JI_ORI1, JR_T1, JR_T1, 0, 0);
    I_STORE(JR_T0, JR_R1, 0);
    I_STORE(JR_T1, JR_R1, ARG_OFF);
    I_PUSH(JR_R1);
    break;
  case JB_BOX:
    /* ALLOC1 fast path and L_alloc1_slow both preserve JR_R0. */
    jc_x_alloc1(b);
    jc_x_store_value(ty, JR_R1, 0);
    I_PUSH(JR_R1);
    break;
  case JB_ALLOC1_SLOW:
    jc_x_call(JH_ALLOC1_SLOW);
    break;

  case JB_ALLOC_BLOCK:
#if defined(__x86_64__)
    I_ADDI(JR_T0, JR_BUMP, a * CELL);
    I_CMP(JR_T0, JR_BEND);
    I_BCOND(JC_HI, b->l1);
#else
    I_OP3(JI_SUB, JR_T0, JR_BEND, JR_BUMP);
    I_CMPI(JR_T0, a * CELL);
    I_BCOND(JC_LO, b->l1);
#endif
    break;
  case JB_CELL_ADDR:
    I_ADDI(b->reg, JR_BUMP, a * CELL);
    break;
  case JB_STORE_AP:
    I_STORE(JR_T0, JR_BUMP, a * CELL);
    I_STORE(JR_T1, JR_BUMP, a * CELL + ARG_OFF);
    break;
  case JB_STORE_COMPACT2:
    jc_i(JI_ORI1, JR_T0, JR_T0, 0, 0);
    if (b->b)
      jc_i(JI_ORI1, JR_T1, JR_T1, 0, 0);
    I_STORE(JR_T0, JR_BUMP, a * CELL);
    I_STORE(JR_T1, JR_BUMP, a * CELL + ARG_OFF);
    break;
  case JB_STORE_VALUE:
    jc_x_store_value(ty, JR_BUMP, a * CELL);
    break;
  case JB_TAKE_BLOCK:
    I_MOV(JR_R0, JR_BUMP);
    I_ADDI(JR_BUMP, JR_BUMP, a * CELL);
    break;
  case JB_BUMP:
    I_ADDI(JR_BUMP, JR_BUMP, a * CELL);
    break;

  case JB_IMM:
    jc_li(b->reg, b->imm, "");
    break;
  case JB_UNBOX_EVALED_ARG:
  case JB_UNBOX_EVALED_SLOT:
    /* The cell got the evaluated node, but a GC since then can have made
     * that node an indirection: it replaces a small Int by the shared one,
     * and it does not redirect a cell whose node it has already marked.
     * (A live stack slot is a root and is always redirected; L_jit_resume
     * also chases D_IND when restoring checkpointed slots.) */
    I_LOAD(b->reg, JR_STK, a * WORD);
    I_LOAD(b->reg, b->reg, ARG_OFF);
    I_LABEL(b->l1);
    I_LOAD(JR_T1, b->reg, 0);
    I_LOAD(b->reg, b->reg, ARG_OFF);
    I_CMP(JR_T1, JR_DIND);
    I_BCOND(JC_EQ, b->l1);
    break;
  case JB_EVAL_UNBOX_ARG:
  case JB_EVAL_UNBOX_SLOT: {
    int lslow = jc_fresh_lbl();
    int ldone = jc_fresh_lbl();
    I_LOAD(JR_R0, JR_STK, a * WORD);
    I_LOAD(JR_R0, JR_R0, ARG_OFF);
    jc_i2imm(JI_TBNZW, JR_R0, 0, lslow, 1);
    I_LOAD(JR_T1, JR_R0, 0);
    if (ty == JT_INT)
      I_CMP(JR_T1, JR_DINT);
    else
      I_CMPI(JR_T1, (int)MK_DATA_TAG(jc_tytag[ty]));
    I_BCOND(JC_EQ, ldone);
    I_LABEL(lslow);
    int r_insn = jc_ninsns;
    jc_x_jit_evala(r_insn, b->l2, b->l3, 0);
    I_LOAD(JR_T1, JR_STK, a * WORD);
    I_STORE(JR_R0, JR_T1, ARG_OFF);
    I_LABEL(ldone);
    if (!b->l1)
      I_LOAD(JR_R0, JR_R0, ARG_OFF);
    break;
  }
  case JB_UNBOX_EVALED_DIRECT:
    I_LOAD(b->reg, JR_STK, a * WORD);
    I_LOAD(b->reg, b->reg, ARG_OFF);
    break;
  case JB_EVAL_UNBOX_DIRECT: {
    int lslow = jc_fresh_lbl();
    int ldone = jc_fresh_lbl();
    I_LOAD(JR_R0, JR_STK, a * WORD);
    jc_i2imm(JI_TBNZW, JR_R0, 0, lslow, 1);
    I_LOAD(JR_T1, JR_R0, 0);
    if (ty == JT_INT)
      I_CMP(JR_T1, JR_DINT);
    else
      I_CMPI(JR_T1, (int)MK_DATA_TAG(jc_tytag[ty]));
    I_BCOND(JC_EQ, ldone);
    I_LABEL(lslow);
    int r_insn = jc_ninsns;
    jc_x_jit_evala(r_insn, b->l2, b->l3, 0);
    I_STORE(JR_R0, JR_STK, a * WORD);
    I_LABEL(ldone);
    if (!b->l1)
      I_LOAD(JR_R0, JR_R0, ARG_OFF);
    break;
  }
  case JB_EVAL_UNBOX_R0: {
    int lslow = jc_fresh_lbl();
    int ldone = jc_fresh_lbl();
    jc_i2imm(JI_TBNZW, JR_R0, 0, lslow, 1);
    I_LOAD(JR_T1, JR_R0, 0);
    if (ty == JT_INT)
      I_CMP(JR_T1, JR_DINT);
    else
      I_CMPI(JR_T1, (int)MK_DATA_TAG(jc_tytag[ty]));
    I_BCOND(JC_EQ, ldone);
    I_LABEL(lslow);
    int r_insn = jc_ninsns;
    jc_x_jit_evala(r_insn, b->a, b->b, 0);
    I_LABEL(ldone);
    I_LOAD(JR_R0, JR_R0, ARG_OFF);
    break;
  }
  case JB_EVAL_UNBOX: {
    int r_insn = jc_ninsns;
    jc_x_jit_evala(r_insn, b->a, b->b, 0);
    I_LOAD(JR_R0, JR_R0, ARG_OFF);
    break;
  }
  case JB_SAVE:
    if (b->reg == JR_R0)
      I_CPUSH(JR_R0);
    else
      I_MOV(b->reg, JR_R0);
    break;
  case JB_ARITH2_IMM:
    p = jc_prim((enum node_tag)a);
    switch (p.code) {
    case JI_ADD:
      if (b->imm == 0)
        break;
      if (b->imm < 4096)
        I_ADDI(JR_R0, JR_R0, (int)b->imm);
      else
        jc_i(JI_SUBI, JR_R0, JR_R0, 0, (int)((uint64_t)0 - b->imm));
      break;
    case JI_SUB:
      if (b->imm == 0)
        break;
      if (b->imm < 4096)
        jc_i(JI_SUBI, JR_R0, JR_R0, 0, (int)b->imm);
      else
        I_ADDI(JR_R0, JR_R0, (int)((uint64_t)0 - b->imm));
      break;
    case JI_SHL:
    case JI_SHR:
    case JI_SAR: {
      int sh = (int)(b->imm & 63);
      if (sh > 0)
        jc_i(p.code == JI_SHL ? JI_SHLI : p.code == JI_SHR ? JI_SHRI : JI_SARI, JR_R0, JR_R0, 0, sh);
      break;
    }
    default:
      jc_fail("bad immediate op");
    }
    break;
  case JB_ARITH2: {
    int lhs, rhs;
    p = jc_prim((enum node_tag)a);
    if (b->b) {
      lhs = JR_R0;
      rhs = JR_T0;
    } else if (b->reg != JR_R0) {
      lhs = b->reg;
      rhs = JR_R0;
    } else {
      I_CPOP(JR_T0);
      lhs = JR_T0;
      rhs = JR_R0;
    }
    if (p.cls == JP_ARITH2 && (ty == JT_INT || ty == JT_INT64)) {
      I_OP3(p.code, JR_R0, lhs, rhs);
    } else if (p.cls == JP_ARITH2) {
      jc_if(JI_FMOVTO, ty, JF_0, lhs, 0);
      jc_if(JI_FMOVTO, ty, JF_1, rhs, 0);
      jc_if(p.code, ty, JF_0, JF_0, JF_1);
      jc_if(JI_FMOVFROM, ty, JR_R0, JF_0, 0);
    } else {
      if (b->l1 >= 0) {
        I_CMPI(rhs, 0);
        I_BCOND(JC_EQ, b->l1);
      }
      switch (p.code) {
      case JD_SQUOT:
        if (b->l2 >= 0) {
          jc_i(JI_CMNI, rhs, 0, 0, 1);
          I_BCOND(JC_NE, b->l3);
          jc_li(JR_T1, (uint64_t)1 << 63, "minBound");
          I_CMP(lhs, JR_T1);
          I_BCOND(JC_EQ, b->l2);
          I_LABEL(b->l3);
        }
        I_OP3(JI_SDIV, JR_R0, lhs, rhs);
        break;
      case JD_SREM:
#if defined(__x86_64__)
        /* On x86-64 idiv traps (SIGFPE) on INT64_MIN % -1; JI_SREM handles rhs == -1 -> 0. */
        I_OP3(JI_SREM, JR_R0, lhs, rhs);
#else
        /* The rem by -1 needs no test: the division gives -lhs (minBound for
         * minBound), so the result is 0, as in the runtime. */
        I_OP3(JI_SDIV, JR_T1, lhs, rhs);
        jc_i4(JI_MSUB, JR_R0, JR_T1, rhs, lhs);
#endif
        break;
      case JD_UQUOT:
        I_OP3(JI_UDIV, JR_R0, lhs, rhs);
        break;
      default:
#if defined(__x86_64__)
        I_OP3(JI_UREM, JR_R0, lhs, rhs);
#else
        I_OP3(JI_UDIV, JR_T1, lhs, rhs);
        jc_i4(JI_MSUB, JR_R0, JR_T1, rhs, lhs);
#endif
        break;
      }
    }
    break;
  }
  case JB_ARITH1:
    p = jc_prim((enum node_tag)a);
    switch (p.code) {
    case JU_INT:
      I_OP2(p.code2, JR_R0, JR_R0);
      break;
    case JU_FP1:
      jc_if(JI_FMOVTO, ty, JF_0, JR_R0, 0);
      jc_if(p.code2, ty, JF_0, JF_0, 0);
      jc_if(JI_FMOVFROM, ty, JR_R0, JF_0, 0);
      break;
    case JU_FROM_SIGNED:
    case JU_FROM_UNSIGNED:
      jc_if(p.code == JU_FROM_SIGNED ? JI_SCVTF : JI_UCVTF, ty, JF_0, JR_R0, 0);
      jc_if(JI_FMOVFROM, ty, JR_R0, JF_0, 0);
      break;
    case JU_TO_INT: {
      bool is_flt = p.ty2 == JT_FLT;
      jc_if(JI_FMOVTO, p.ty2, JF_0, JR_R0, 0);
      jc_i(JI_SHLI, JR_T0, JR_R0, 0, is_flt ? 33 : 1);
      jc_i(JI_SHRI, JR_T0, JR_T0, 0, is_flt ? 56 : 53);
      I_CMPI(JR_T0, is_flt ? 190 : 1086);
      I_BCOND(JC_HS, b->l1);
      jc_if(JI_FCVTZS, p.ty2, JR_R0, JF_0, 0);
      I_LABEL(b->l2);
      break;
    }
    case JU_FP_TO_FP:
      jc_if(JI_FMOVTO, p.ty2, JF_0, JR_R0, 0);
      jc_if(JI_FCVT, ty, JF_0, JF_0, 0);
      jc_if(JI_FMOVFROM, ty, JR_R0, JF_0, 0);
      break;
    case JU_FROM_FLT:
      I_OP2(JI_MOVW, JR_R0, JR_R0);
      break;
    default:                    /* JU_CAST: no code */
      break;
    }
    break;
  case JB_TO_INT_SLOW: {
    bool is_flt = ty == JT_FLT;
    int lshift = jc_fresh_lbl();
    I_CMPI(JR_T0, is_flt ? 255 : 2047);
    I_BCOND(JC_EQ, b->l1);
    I_CMPI(JR_T0, is_flt ? 214 : 1139);
    I_BCOND(JC_LO, lshift);
    jc_li(JR_R0, 0, "");
    I_B(b->l2);
    I_LABEL(lshift);
    if (is_flt) {
      jc_i(JI_SHLI, JR_T1, JR_R0, 0, 32);
      jc_i(JI_SARI, JR_T1, JR_T1, 0, 63);
    } else {
      jc_i(JI_SARI, JR_T1, JR_R0, 0, 63);
    }
    jc_i(JI_SHLI, JR_R0, JR_R0, 0, is_flt ? 41 : 12);
    jc_i(JI_SHRI, JR_R0, JR_R0, 0, is_flt ? 41 : 12);
    jc_li(JR_R1, is_flt ? ((uint64_t)1 << 23) : ((uint64_t)1 << 52), is_flt ? "1<<23" : "1<<52");
    I_OP3(JI_OR, JR_R0, JR_R0, JR_R1);
    jc_i(JI_SUBI, JR_T0, JR_T0, 0, is_flt ? 150 : 1075);
    I_OP3(JI_SHL, JR_R0, JR_R0, JR_T0);
    I_OP3(JI_XOR, JR_R0, JR_R0, JR_T1);
    I_OP3(JI_SUB, JR_R0, JR_R0, JR_T1);
    I_B(b->l2);
    break;
  }
  case JB_CMP_IMM:
    if (b->imm < 4096)
      I_CMPI(JR_R0, (int)b->imm);
    else
      jc_i(JI_CMNI, JR_R0, 0, 0, (int)((uint64_t)0 - b->imm));
    break;
  case JB_CMP: {
    int lhs, rhs;
    if (b->b) {
      lhs = JR_R0;
      rhs = JR_T0;
    } else if (b->reg != JR_R0) {
      lhs = b->reg;
      rhs = JR_R0;
    } else {
      I_CPOP(JR_T0);
      lhs = JR_T0;
      rhs = JR_R0;
    }
    if (ty == JT_INT || ty == JT_INT64) {
      I_CMP(lhs, rhs);
    } else {
      jc_if(JI_FMOVTO, ty, JF_0, lhs, 0);
      jc_if(JI_FMOVTO, ty, JF_1, rhs, 0);
      jc_if(JI_FCMP, ty, JF_0, JF_1, 0);
    }
    break;
  }

  case JB_SEQ_DIRECT: {
    int lslow = jc_fresh_lbl();
    int ldone = jc_fresh_lbl();
    I_LOAD(JR_R0, JR_STK, a * WORD);
    jc_x_whnf_check(lslow, ldone);
    I_LABEL(lslow);
    int r_insn = jc_ninsns;
    I_CPUSH(JR_STK);
    jc_x_jit_evala(r_insn, b->l2, b->l3, JSF_SAVED_STK);
    I_CPOP(JR_T1);
    I_CMP(JR_STK, JR_T1);
    I_BCOND(JC_EQ, b->l1);
    jc_i(JI_LOADU, JR_R0, JR_T1, 0, -WORD);
    I_LABEL(b->l1);
    I_MOV(JR_STK, JR_T1);
    I_STORE(JR_R0, JR_STK, a * WORD);
    I_LABEL(ldone);
    break;
  }
  case JB_SEQ_EVAL: {
    int lslow = jc_fresh_lbl();
    int ldone = jc_fresh_lbl();
    jc_x_whnf_check(lslow, ldone);
    I_LABEL(lslow);
    int r_insn = jc_ninsns;
    I_CPUSH(JR_STK);
    jc_x_jit_evala(r_insn, b->a, b->b, JSF_SAVED_STK);
    I_CPOP(JR_STK);
    I_LABEL(ldone);
    break;
  }

  case JB_CASE_TAG:
    jc_i2imm(JI_UBFXW, JR_T2, JR_R0, PTR_TAG_BITS + PTR_TAG_TAG_BITS, PTR_TAG_NCON_BITS);
    break;
  case JB_CASE_TAG_COMPACT: {
    int lvirt = jc_fresh_lbl();
    int ldone = jc_fresh_lbl();
    jc_i2imm(JI_TBNZW, JR_R0, 0, lvirt, 1);
    I_LOAD(JR_T2, JR_R0, ARG_OFF);
    jc_i(JI_ANDIW_BITS, JR_T2, JR_T2, 0, 1);
    if (b->b)
      jc_li(JR_T3, 0, "");
    I_B(ldone);
    I_LABEL(lvirt);
    jc_i2imm(JI_UBFXW, JR_T2, JR_R0, PTR_TAG_BITS + PTR_TAG_TAG_BITS, PTR_TAG_NCON_BITS);
    if (b->b)
      jc_i(JI_SHRIW, JR_T3, JR_R0, 0, PTR_TAG_BITS + PTR_TAG_TAG_BITS + PTR_TAG_NCON_BITS);
    I_LABEL(ldone);
    break;
  }
  case JB_CASE_NFIELDS:
    jc_i(JI_SHRIW, JR_T3, JR_R0, 0, PTR_TAG_BITS + PTR_TAG_TAG_BITS + PTR_TAG_NCON_BITS);
    break;
  case JB_CASE_MATCH:
    jc_i(JI_CMPIW, JR_T2, 0, 0, a);
    I_BCOND(JC_EQ, b->l1);
    break;
  case JB_BRANCH_COMPACT:
    jc_i2imm(JI_TBZW, JR_R0, 0, b->l1, 1);
    break;
  case JB_UNPACK_COMPACT2:
    I_LOAD(JR_T0, JR_R0, 0);
    I_LOAD(JR_T1, JR_R0, ARG_OFF);
    jc_i(JI_BIC1, JR_T0, JR_T0, 0, 0);
    if (a)
      jc_i(JI_BIC1, JR_T1, JR_T1, 0, 0);
    I_PUSH(JR_T1);
    I_PUSH(JR_T0);
    break;
  case JB_CASE_DEFAULT:
    jc_i(JI_ADDSTKW, JR_T3, 0, 0, 0);
    break;

  case JB_POP_PAIR:
    jc_i(JI_POP2, JR_T1, JR_T0, 0, 0);
    break;
  case JB_OVERWRITE_REDEX:
    I_LOAD(JR_T2, JR_STK, a * WORD);
    I_ADDI(JR_STK, JR_STK, a * WORD);
    I_STORE(JR_T0, JR_T2, 0);
    I_STORE(JR_T1, JR_T2, ARG_OFF);
    I_MOV(JR_R0, JR_T0);
    break;
  case JB_SETIND_REDEX:
    I_LOAD(JR_T1, JR_STK, (a - 1) * WORD);
    I_ADDI(JR_STK, JR_STK, a * WORD);
    I_STORE(JR_DIND, JR_T1, 0);
    I_STORE(JR_R0, JR_T1, ARG_OFF);
    break;
  case JB_RETURN_VALUE:
    I_LOAD(JR_T1, JR_STK, (a - 1) * WORD);
    I_ADDI(JR_STK, JR_STK, a * WORD);
    jc_x_store_value(ty, JR_T1, 0);
    I_MOV(JR_R0, JR_T1);
    break;
  case JB_RETURN_COMPACT2:
    I_LOAD(JR_T2, JR_STK, (a - 1) * WORD);
    I_ADDI(JR_STK, JR_STK, a * WORD);
    jc_i(JI_ORI1, JR_T0, JR_T0, 0, 0);
    if (b->b)
      jc_i(JI_ORI1, JR_T1, JR_T1, 0, 0);
    I_STORE(JR_T0, JR_T2, 0);
    I_STORE(JR_T1, JR_T2, ARG_OFF);
    I_MOV(JR_R0, JR_T2);
    break;
  case JB_RETURN_CON:
    for (int i = 0; i < a - 1; i++) {
      if (i == 0) {
        I_PUSH(JR_R0);
      } else {
        I_ADDI(JR_T0, JR_R0, i * CELL);
        I_PUSH(JR_T0);
      }
    }
    jc_li(JR_R0, b->imm, "");
    break;
  case JB_TAIL_JIT:
    for (int i = 0; i < a - 1; i++) {
      if (i == 0) {
        I_PUSH(JR_R0);
      } else {
        I_ADDI(JR_T0, JR_R0, i * CELL);
        I_PUSH(JR_T0);
      }
    }
    if (a >= 2)
      jc_li(JR_R0, b->imm, "D_JIT");
    jc_i(JI_SUBSIW, JR_SLICE, JR_SLICE, 0, 1);
    I_BCOND(JC_LE, b->l1);
    {
      struct jc_insn *ti = jc_insn(JI_JMP_ABS);
      ti->imm64 = (uint64_t)(uintptr_t)JIT((NODEPTR){ .node_bits = (tag_t)b->imm })->jd_code;
      ti->cmt = "jit_code";
    }
    break;
  case JB_PUSH_SPINE:
    for (int i = 0; i < a - 1; i++) {
      if (i == 0) {
        I_PUSH(JR_R0);
      } else {
        I_ADDI(JR_T0, JR_R0, i * CELL);
        I_PUSH(JR_T0);
      }
    }
    if (b->b)
      jc_li(JR_R0, b->imm, "");
    else
      I_MOV(JR_R0, JR_T3);
    break;
  case JB_MOVE_ARGS: {
    /* The parameters of the loop are in slots 2.., and the new arguments on
     * top of the b slots. */
    int cur = b->b + a;
    for (int i = 0; i < a; i++) {
      I_LOAD(JR_T0, JR_STK, (a - 1 - i) * WORD);
      I_STORE(JR_T0, JR_STK, (cur - 1 - (2 + i)) * WORD);
    }
    I_ADDI(JR_STK, JR_STK, (cur - (2 + a)) * WORD);
    break;
  }

  case JB_CCALL: {
    const struct ffi_entry *fe = (const struct ffi_entry *)(uintptr_t)b->imm;
    const char *sig = fe->ffi_sig;
    int n = fe->ffi_arity;
    uint8_t idx[JC_MAX_CCALL_ARGS];
    uint8_t kind[JC_MAX_CCALL_ARGS];
    uint8_t ngpr = 0, nfp = 0;
    for (int i = 0; i < n; i++) {
      char c = sig[1 + i];
      if (c == 'd' || c == 'f') {
        kind[i] = (uint8_t)c;
        idx[i] = nfp++;
      } else {
        kind[i] = 'g';
        idx[i] = ngpr++;
      }
    }
    /* Abort via T_IO_PERFORMIO if rnfNoErr is active (never call C under doing_rnf). */
    jc_i(JI_CHECK_RNF, 0, 0, 0, b->l1);
    /* Move last arg from JR_R0 first, then pop args n-2..0 from C stack. */
    for (int i = n - 1; i >= 0; i--) {
      struct jc_insn *ai = jc_insn(JI_CCALL_ARG);
      ai->ty = kind[i];
      ai->a = idx[i];
      ai->b = (i == n - 1) ? 0 : 1;
    }
    jc_i(JI_EV_SAVE, 0, 0, 0, 0);
    {
      struct jc_insn *ci = jc_insn(JI_CCALL_CALL);
      ci->imm64 = (uint64_t)(uintptr_t)fe->ffi_cfunc;
      ci->cmt = fe->ffi_name;
    }
    jc_i(JI_EV_LOAD, 0, 0, 0, 0);
    if (sig[0] == 'd' || sig[0] == 'f' || sig[0] == 'i' || sig[0] == 'u') {
      struct jc_insn *ri = jc_insn(JI_CCALL_RET);
      ri->ty = (uint8_t)sig[0];
    }
    break;
  }
  case JB_RNF_ABORT: {
    jc_li(JR_R0, combPERFORMIO.node_bits, "IO.performIO");
    int r_insn = jc_ninsns;
    jc_x_jit_evala(r_insn, b->a, b->b, 0);
    break;
  }
  case JB_ARR_READ: {
    _Static_assert(sizeof(NODEPTR) == 8, "JB_ARR_READ assumes 8-byte NODEPTR");
    if (b->reg == JR_R0)
      I_CPOP(JR_T0);
    else
      I_MOV(JR_T0, b->reg);
#if WANT_BOUNDSCHECK
    I_LOAD(JR_T1, JR_R0, (int)offsetof(struct ioarray, size));
    I_CMP(JR_T0, JR_T1);
    I_BCOND(JC_HS, b->l1);
#endif
    jc_i(JI_SHLI, JR_T0, JR_T0, 0, 3);
    I_OP3(JI_ADD, JR_T0, JR_T0, JR_R0);
    I_LOAD(JR_R0, JR_T0, (int)offsetof(struct ioarray, array));
    I_PUSH(JR_R0);
    break;
  }
  case JB_ARR_WRITE: {
    _Static_assert(sizeof(NODEPTR) == 8, "JB_ARR_WRITE assumes 8-byte NODEPTR");
    if (b->reg == JR_R0)
      I_CPOP(JR_T0);
    else
      I_MOV(JR_T0, b->reg);
    I_POP(JR_T2);
#if WANT_BOUNDSCHECK
    I_LOAD(JR_T1, JR_R0, (int)offsetof(struct ioarray, size));
    I_CMP(JR_T0, JR_T1);
    I_BCOND(JC_HS, b->l1);
#endif
    jc_i(JI_SHLI, JR_T0, JR_T0, 0, 3);
    I_OP3(JI_ADD, JR_T0, JR_T0, JR_R0);
    I_STORE(JR_T2, JR_T0, (int)offsetof(struct ioarray, array));
    break;
  }
  case JB_BS_READ: {
    int shift, mem_imm, val_ty;
    jc_bs_kind_info(b->a, &shift, &mem_imm, &val_ty);
    if (b->reg == JR_R0)
      I_CPOP(JR_T0);
    else
      I_MOV(JR_T0, b->reg);
#if WANT_BOUNDSCHECK
    I_LOAD(JR_T1, JR_R0, (int)offsetof(struct forptr, payload.bs_size));
    if (shift > 0)
      jc_i(JI_SHRI, JR_T1, JR_T1, 0, shift);
    I_CMP(JR_T0, JR_T1);
    I_BCOND(JC_HS, b->l1);
#endif
    I_LOAD(JR_T1, JR_R0, (int)offsetof(struct forptr, payload.bs_array));
    if (shift > 0)
      jc_i(JI_SHLI, JR_T0, JR_T0, 0, shift);
    I_OP3(JI_ADD, JR_T0, JR_T0, JR_T1);
    jc_i(JI_LOADM, JR_R0, JR_T0, 0, mem_imm);
    break;
  }
  case JB_BS_WRITE: {
    int shift, mem_imm, val_ty;
    jc_bs_kind_info(b->a, &shift, &mem_imm, &val_ty);
    if (b->reg == JR_R0)
      I_CPOP(JR_T0);
    else
      I_MOV(JR_T0, b->reg);
    I_CPOP(JR_T2);
#if WANT_BOUNDSCHECK
    I_LOAD(JR_T1, JR_R0, (int)offsetof(struct forptr, payload.bs_size));
    if (shift > 0)
      jc_i(JI_SHRI, JR_T1, JR_T1, 0, shift);
    I_CMP(JR_T0, JR_T1);
    I_BCOND(JC_HS, b->l1);
#endif
    I_LOAD(JR_T1, JR_R0, (int)offsetof(struct forptr, payload.bs_array));
    if (shift > 0)
      jc_i(JI_SHLI, JR_T0, JR_T0, 0, shift);
    I_OP3(JI_ADD, JR_T0, JR_T0, JR_T1);
    jc_i(JI_STOREM, JR_T2, JR_T0, 0, mem_imm < 0 ? -mem_imm : mem_imm);
    break;
  }
  case JB_PIO_ARR_READ: {
    _Static_assert(sizeof(NODEPTR) == 8, "JB_PIO_ARR_READ assumes 8-byte NODEPTR");
    if (b->reg == JR_R0)
      I_CPOP(JR_T0);
    else
      I_MOV(JR_T0, b->reg);
    jc_i(JI_CHECK_RNF, 0, 0, 0, b->l2);
#if WANT_BOUNDSCHECK
    I_LOAD(JR_T1, JR_R0, (int)offsetof(struct ioarray, size));
    I_CMP(JR_T0, JR_T1);
    I_BCOND(JC_HS, b->l1);
#endif
    jc_i(JI_SHLI, JR_T0, JR_T0, 0, 3);
    I_OP3(JI_ADD, JR_T0, JR_T0, JR_R0);
    I_LOAD(JR_R0, JR_T0, (int)offsetof(struct ioarray, array));
    break;
  }
  case JB_PIO_BS_READ: {
    int shift, mem_imm, val_ty;
    jc_bs_kind_info(b->a, &shift, &mem_imm, &val_ty);
    if (b->reg == JR_R0)
      I_CPOP(JR_T0);
    else
      I_MOV(JR_T0, b->reg);
    jc_i(JI_CHECK_RNF, 0, 0, 0, b->l2);
#if WANT_BOUNDSCHECK
    I_LOAD(JR_T1, JR_R0, (int)offsetof(struct forptr, payload.bs_size));
    if (shift > 0)
      jc_i(JI_SHRI, JR_T1, JR_T1, 0, shift);
    I_CMP(JR_T0, JR_T1);
    I_BCOND(JC_HS, b->l1);
#endif
    I_LOAD(JR_T1, JR_R0, (int)offsetof(struct forptr, payload.bs_array));
    if (shift > 0)
      jc_i(JI_SHLI, JR_T0, JR_T0, 0, shift);
    I_OP3(JI_ADD, JR_T0, JR_T0, JR_T1);
    jc_i(JI_LOADM, JR_R0, JR_T0, 0, mem_imm);
    break;
  }
  case JB_DIVIDE_BY_ZERO:
    if (a > 0)
      jc_x_set_redex_raise(a - 1, exn_dividebyzero, "exn_div0");
    break;
  case JB_OVERFLOW:
    if (a > 0)
      jc_x_set_redex_raise(a - 1, exn_overflow, "exn_ovf");
    break;

  default:                      /* a block that is only there for the listing */
    break;
  }
}

/*****************************************************************************/
/* The listing. */

static void
jc_pp_block(FILE *f, struct jc_block *b)
{
  const char *name = jc_bname[b->op];
  const char *reg = ja_regname(b->reg);
  struct jc_exp lit = { .kind = JE_LIT, .ty = b->ty, .bits = b->imm };
  int k, n;

  if (b->op == JB_LABEL) {
    fprintf(f, "L%d:\n", b->l1);
    return;
  }
  fprintf(f, "; ");
  switch (b->op) {
  case JB_JUMP: case JB_SLICE_CHECK:
    fprintf(f, "%s L%d", name, b->l1);
    break;
  case JB_BRANCH:
    fprintf(f, "%s_%s L%d", name, ja_cond[b->cond].name, b->l1);
    break;
  case JB_TAIL_JUMP:
    fprintf(f, "%s %s", name, jc_hname[b->a]);
    break;
  case JB_CHECK_STACK: case JB_CHECK_ARITY: case JB_ALLOC_BLOCK: case JB_CASE_MATCH:
    fprintf(f, "%s %d L%d", name, b->a, b->l1);
    break;
  case JB_LOAD_DIRECT: case JB_LOAD_SLOT:
    fprintf(f, "%s %s <- %s", name, reg, jc_varname(b->var));
    break;
  case JB_LOAD_ARG:
    fprintf(f, "%s %s <- %s (param %d)", name, reg, jc_varname(b->var), b->b);
    break;
  case JB_LOAD_REF:
    fprintf(f, "%s %s <- #%d (", name, reg, b->b);
    if (b->var != JC_NOVAR)
      fprintf(f, "%s", jc_varname(b->var));
    else
      jc_pp_leaf(f, &lit);
    fprintf(f, ")");
    break;
  case JB_LOAD_CON: case JB_PUSH_CON:
    get_CON_info((NODEPTR){ .node_bits = (tag_t)b->imm }, &k, &n);
    if (b->op == JB_LOAD_CON)
      fprintf(f, "%s %s <- C_%d_%d", name, reg, k, n);
    else
      fprintf(f, "%s C_%d_%d", name, k, n);
    break;
  case JB_LOAD_PRIM: case JB_PUSH_PRIM:
    k = (int)get_VIRT_TAG((NODEPTR){ .node_bits = (tag_t)b->imm });
    if (b->op == JB_LOAD_PRIM)
      fprintf(f, "%s %s <- %s (tag %d)", name, reg, TAGNAME(k) ? TAGNAME(k) : "?", k);
    else
      fprintf(f, "%s %s (tag %d)", name, TAGNAME(k) ? TAGNAME(k) : "?", k);
    break;
  case JB_PUSH: case JB_POP:
    fprintf(f, "%s %s", name, reg);
    break;
  case JB_CELL_ADDR:
    fprintf(f, "%s %s <- #%d", name, reg, b->a);
    break;
  case JB_MKAP:
    fprintf(f, "%s L%d L%d", name, b->l1, b->l2);
    break;
  case JB_MKCOMPACT2:
    fprintf(f, "%s C_%d_2 L%d L%d", name, b->a, b->l1, b->l2);
    break;
  case JB_BOX:
    fprintf(f, "%s_D%s L%d L%d", name, jc_tyname[b->ty], b->l1, b->l2);
    break;
  case JB_STORE_VALUE:
    fprintf(f, "STORE_D%s #%d", jc_tyname[b->ty], b->a);
    break;
  case JB_STORE_AP:
    fprintf(f, "%s #%d", name, b->a);
    break;
  case JB_STORE_COMPACT2:
    fprintf(f, "%s #%d C_%d_2", name, b->a, b->b);
    break;
  case JB_IMM:
    fprintf(f, "%s_IMM %s <- ", jc_tyname[b->ty], reg);
    jc_pp_leaf(f, &lit);
    break;
  case JB_UNBOX_EVALED_ARG: case JB_UNBOX_EVALED_SLOT: case JB_UNBOX_EVALED_DIRECT:
    fprintf(f, "%s %s <- %s", name, reg, jc_varname(b->var));
    break;
  case JB_EVAL_UNBOX_ARG: case JB_EVAL_UNBOX_SLOT:
  case JB_EVAL_UNBOX_DIRECT:
    fprintf(f, "%s%s %s", b->l1 ? "EVAL_BOXED_" : "",
            b->l1 ? (b->op == JB_EVAL_UNBOX_ARG ? "ARG" : b->op == JB_EVAL_UNBOX_SLOT ? "SLOT" : "DIRECT") : name,
            jc_varname(b->var));
    break;
  case JB_EVAL_UNBOX_R0:
    fprintf(f, "%s_%s", name, jc_tyname[b->ty]);
    break;
  case JB_SEQ_DIRECT:
  case JB_LET1: case JB_SELF_TAIL_CALL:
    fprintf(f, "%s %s", name, jc_varname(b->var));
    break;
  case JB_SAVE:
    if (b->reg != JR_R0)
      fprintf(f, "%s %s", name, reg);
    else
      fprintf(f, "%s", name);
    break;
  case JB_ARITH2_IMM:
    fprintf(f, "%s_%s_IMM %"PRId64, jc_tyname[b->ty], TAGNAME(b->a), (int64_t)b->imm);
    break;
  case JB_ARITH2: case JB_ARITH1:
    fprintf(f, "%s_%s", jc_tyname[b->ty], TAGNAME(b->a));
    break;
  case JB_CMP_OP:
    fprintf(f, "%s_CMP %s", jc_tyname[b->ty], TAGNAME(b->a));
    break;
  case JB_CMP_IMM:
    fprintf(f, "%s %"PRId64, name, (int64_t)b->imm);
    break;
  case JB_CMP:
    fprintf(f, "%s_%s", name, jc_tyname[b->ty]);
    break;
  case JB_ARM:
    fprintf(f, "%s C_%d_%d", name, b->a, b->b);
    for (int i = 0; i < b->b; i++)
      fprintf(f, " %s", jc_varname(b->vars[i]));
    break;
  case JB_ARM_BOOL:
    fprintf(f, "ARM %s", b->a ? "True" : "False");
    break;
  case JB_ARM_ORD: {
    static const char *const ord_name[3] = { "LT", "EQ", "GT" };
    fprintf(f, "ARM %s", ord_name[b->a]);
    break;
  }
  case JB_LET1_STRICT:
    fprintf(f, "%s_%s %s", name, jc_tyname[b->ty], jc_varname(b->var));
    break;
  case JB_OVERWRITE_REDEX: case JB_SETIND_REDEX:
    fprintf(f, "%s (pop=%d)", name, b->a);
    break;
  case JB_RETURN_VALUE:
    fprintf(f, "RETURN_D%s (pop=%d)", jc_tyname[b->ty], b->a);
    break;
  case JB_RETURN_CON:
    get_CON_info((NODEPTR){ .node_bits = (tag_t)b->imm }, &k, &n);
    fprintf(f, "RETURN_CON C_%d_%d (n=%d)", k, n, b->a);
    break;
  case JB_TAIL_JIT:
    fprintf(f, "TAIL_JIT (n=%d) L%d", b->a, b->l1);
    break;
  case JB_PUSH_SPINE:
    fprintf(f, "PUSH_SPINE (n=%d)", b->a);
    break;
  case JB_SELF_LOOP_PROLOGUE: case JB_SLOW_BLOCK: case JB_TAKE_BLOCK: case JB_BUMP: case JB_DROP: case JB_MOVE_ARGS:
    fprintf(f, "%s %d", name, b->a);
    break;
  case JB_CCALL: {
    const struct ffi_entry *fe = (const struct ffi_entry *)(uintptr_t)b->imm;
    fprintf(f, "CCALL %s (%s) rnf=L%d", fe->ffi_name, fe->ffi_sig, b->l1);
    break;
  }
#if WANT_BOUNDSCHECK
  case JB_ARR_READ:
  case JB_ARR_WRITE:
    fprintf(f, "%s err=L%d", name, b->l1);
    break;
  case JB_BS_READ:
  case JB_BS_WRITE:
    fprintf(f, "%s kind=%d err=L%d", name, b->a, b->l1);
    break;
  case JB_PIO_ARR_READ:
    fprintf(f, "%s rnf=L%d err=L%d", name, b->l2, b->l1);
    break;
  case JB_PIO_BS_READ:
    fprintf(f, "%s kind=%d rnf=L%d err=L%d", name, b->a, b->l2, b->l1);
    break;
#else
  case JB_BS_READ:
  case JB_BS_WRITE:
    fprintf(f, "%s kind=%d", name, b->a);
    break;
  case JB_PIO_ARR_READ:
    fprintf(f, "%s rnf=L%d", name, b->l2);
    break;
  case JB_PIO_BS_READ:
    fprintf(f, "%s kind=%d rnf=L%d", name, b->a, b->l2);
    break;
#endif
  default:
    fprintf(f, "%s", name);
    break;
  }
  fprintf(f, "\n");
}

/*****************************************************************************/
/* Compiling a function. */

/* Make a D_JIT node. */
static NODEPTR
jc_mkjit(const uint8_t *code, int nbytes, int arity, int nrefs, const NODEPTR *refs, NODEPTR orig)
{
  if (++jc_nodes > JC_MAX_NODES)
    jc_fail("too many functions");
  const char *err = "out of memory";
  struct jit_desc *jd = new_jit_raw_try(jc_eng, code, (size_t)nbytes, (uint32_t)arity,
                                        (size_t)nrefs, refs, orig, true, &err);
  if (!jd)
    jc_fail(err);
  NODEPTR n = alloc_node(jc_eng, D_JIT);
  JIT(n) = jd;
  return n;
}

/* Expand and assemble the blocks. */
static int
jc_assemble(struct jc_block *blocks, uint8_t **code)
{
  jc_insns = 0;
  jc_ninsns = jc_maxinsns = 0;
  for (struct jc_block *b = blocks; b; b = b->next) {
    b->first = jc_ninsns;
    jc_expand(b);
  }
  return ja_assemble(jc_insns, jc_ninsns, jc_cg.next_lbl, code);
}

static void
jc_list(FILE *f, struct jc_block *blocks)
{
  bool show_blocks = (jc_debug & JD_ABSTR) != 0;
  bool show_asm = (jc_debug & JD_ASM) != 0;
  for (struct jc_block *b = blocks; b; b = b->next) {
    if (show_blocks && (b->op != JB_LABEL || !show_asm))
      jc_pp_block(f, b);
    if (show_asm) {
      int end = b->next ? b->next->first : jc_ninsns;
      for (int i = b->first; i < end; i++)
        ja_list_insn(f, jc_insns, i);
    }
  }
  if (show_asm)
    ja_list_pool(f);
}

/* Compile the function expr, which has no case, let, or lambda that is not
 * in tail position.  self is its name for itself, if it has one, and name
 * its name for the listing. */
static NODEPTR
jc_fun(struct jc_env *base_env, int self, struct jc_exp *expr, NODEPTR orig, int name)
{
  struct jc_exp *body;
  int arity = jc_peel_lams(expr, &body);
  bool self_loop = self != JC_NOVAR && arity > 0 && jc_has_tail_self_call(self, arity, body);
  struct jc_env *env = base_env;

  memset(&jc_cg, 0, sizeof jc_cg);
  jc_cg.yield_lbl = -1;
  jc_cg.r0_var = JC_NOVAR;
  /* The self loop prologue pushes self and the arguments, 1 + arity words,
   * and then keeps the redex and self below the arguments,
   * so its depth 2 + arity is 2 words below the entry stack pointer. */
  jc_cg.self_slot = (self_loop || arity == 0) ? 1 : 0;
  jc_cg.max_push = self_loop ? 1 + arity : (arity == 0 ? 2 : 0);
  jc_cg.depth_base = self_loop ? -arity : 0;
  jc_cg.self_loop = self_loop;

  int *params = jc_params(expr, arity);
  int lret = jc_fresh_lbl();
  if (arity > 0)
    jc_emit_a(JB_CHECK_ARITY, arity)->l1 = lret;
  if (self_loop) {
    /* The slots are the redex, the function, and the arguments. */
    struct jc_loop loop = { self, arity, jc_fresh_lbl() };
    for (int i = arity; i-- > 0; )
      env = jc_bind(env, params[i], JN_DIRECT, 2 + i, false);
    env = jc_bind(env, self, JN_DIRECT, 1, true);
    jc_emit_a(JB_SELF_LOOP_PROLOGUE, arity);
    jc_emit_l(JB_LABEL, loop.label);
    int lbody = jc_fresh_lbl();
    int lyield = jc_fresh_lbl();
    jc_emit_l(JB_SLICE_CHECK, lyield);
    jc_emit_l(JB_LABEL, lbody);
    jc_stub_l(JB_LABEL, lyield);
    jc_emit_to(&jc_cg.stubs, JB_JIT_YIELD)->a = 2 + arity;
    jc_stub_l(JB_JUMP, lbody);
    jc_tail(&loop, 0, 2 + arity, env, body);
  } else if (arity == 0) {
    /* Slot 0 is the redex, slot 1 is the function (kept separate so resched()
     * checkpointing can overwrite redex without clobbering self). */
    if (self != JC_NOVAR)
      env = jc_bind(env, self, JN_DIRECT, 0, false);
    jc_emit(JB_PUSH_SELF_ENTRY);
    jc_emit(JB_PUSH_SELF_ENTRY);
    jc_tail(0, 0, 2, env, body);
  } else {
    /* Slot 0 is the function; the arguments stay on the spine. */
    for (int i = arity; i-- > 0; )
      env = jc_bind(env, params[i], JN_PARAM, i, false);
    if (self != JC_NOVAR)
      env = jc_bind(env, self, JN_DIRECT, 0, true);
    jc_emit(JB_PUSH_SELF_ENTRY);
    jc_tail(0, arity, 1, env, body);
  }
  if (arity > 0) {
    jc_emit_l(JB_LABEL, lret);
    jc_emit(JB_UNDERFLOW_RET);
    jc_emit_a(JB_TAIL_JUMP, JH_RET);
  }
  /* The whole function: the stack check, the code, the stubs, and the stack overflow. */
  int lstackerr = jc_fresh_lbl();
  struct jc_blist all = { 0, 0 };
  struct jc_block *b = jc_emit_to(&all, JB_CHECK_STACK);
  b->a = jc_cg.max_push;
  b->l1 = lstackerr;
  jc_append(&all, jc_cg.code);
  jc_append(&all, jc_cg.stubs);
  jc_emit_to(&all, JB_LABEL)->l1 = lstackerr;
  jc_emit_to(&all, JB_STACK_OVERFLOW);
  jc_emit_to(&all, JB_TAIL_JUMP)->a = JH_STACKERR;

  if (jc_cg.max_push < 0 || jc_cg.max_push > UINT16_MAX)
    jc_fail("stack too deep");
  uint8_t *code;
  int nbytes = jc_assemble(all.head, &code);
  if (jc_debug & (JD_LIFT | JD_ABSTR | JD_ASM)) {
    fprintf(stderr, "=== JIT%s%s arity=%d nbytes=%d nrefs=%d ===\n", name != JC_NOVAR ? " " : "",
            name != JC_NOVAR ? jc_varname(name) : "", arity, nbytes, jc_cg.nrefs);
    if (jc_debug & JD_LIFT)
      jc_pp_tail(stderr, expr, 0);
    if (jc_debug & (JD_ABSTR | JD_ASM))
      jc_list(stderr, all.head);
  }
  NODEPTR fn = jc_mkjit(code, nbytes, arity, jc_cg.nrefs, jc_cg.refs, orig);
  struct jit_desc *jd = JIT(fn);
  jd->jd_aux2 = (uint16_t)jc_cg.max_push;
  if (jc_cg.nsites > 0) {
    struct jit_site *sites = MALLOC((size_t)jc_cg.nsites * sizeof(struct jit_site));
    if (!sites)
      jc_fail("out of memory");
    for (int i = 0; i < jc_cg.nsites; i++) {
      sites[i].js_ret_off    = (uint32_t)ja_offs[jc_cg.sites[i].ret_insn];
      sites[i].js_resume_off = (uint32_t)ja_offs[jc_cg.sites[i].resume_insn];
      sites[i].js_depth      = jc_cg.sites[i].depth;
      sites[i].js_cpush      = jc_cg.sites[i].cpush;
      sites[i].js_flags      = jc_cg.sites[i].flags;
    }
    jd->jd_aux = sites;
    jd->jd_aux1 = (uint32_t)jc_cg.nsites;
  }
  return fn;
}

/*****************************************************************************/
/* Lambda lifting: the lambdas, and the cases and lets that are not in tail
 * position, become functions of their own, which take the free variables of
 * the expression as parameters.  They are compiled, and the expression is
 * replaced by a call.  A foreign function becomes a reference to its node. */

/* A list of variables. */
struct jc_vars { struct jc_vars *next; int var; };

static bool
jc_elem(int v, struct jc_vars *vs)
{
  for (; vs; vs = vs->next)
    if (vs->var == v)
      return true;
  return false;
}

/* The state of the lifting: the environment with the functions made so far,
 * and the number of the next one. */
struct jc_lift { struct jc_env *env; int n; };

static NODEPTR jc_lifted_fun(struct jc_env *base_env, int *next_id, int self, NODEPTR orig, struct jc_exp *expr, int name);

/* The free variables of the expression that are in outer, in the order they occur. */
struct jc_fvs { int *vars; int n, max; struct jc_vars *outer; };

static void
jc_fv(struct jc_fvs *fv, struct jc_vars *bound, struct jc_exp *e)
{
  struct jc_vars b;
  switch (e->kind) {
  case JE_VAR:
    if (!jc_elem(e->var, fv->outer) || jc_elem(e->var, bound))
      return;
    for (int i = 0; i < fv->n; i++)
      if (fv->vars[i] == e->var)
        return;
    if (fv->n >= fv->max) {
      int max = fv->max ? 2 * fv->max : 8;
      int *vars = jc_alloc((size_t)max * sizeof(int));
      if (fv->n)
        memcpy(vars, fv->vars, (size_t)fv->n * sizeof(int));
      fv->vars = vars;
      fv->max = max;
    }
    fv->vars[fv->n++] = e->var;
    return;
  case JE_LAM:
    b = (struct jc_vars){ bound, e->var };
    jc_fv(fv, &b, e->a);
    return;
  case JE_APP:
    jc_fv(fv, bound, e->a);
    jc_fv(fv, bound, e->b);
    return;
  case JE_CASE:
    jc_fv(fv, bound, e->a);
    for (int j = 0; j < e->narms; j++) {
      struct jc_arm *arm = &e->arms[j];
      struct jc_vars *bs = jc_alloc((size_t)(arm->n + 1) * sizeof(struct jc_vars));
      struct jc_vars *bb = bound;
      for (int i = 0; i < arm->n; i++) {
        bs[i] = (struct jc_vars){ bb, arm->vars[i] };
        bb = &bs[i];
      }
      jc_fv(fv, bb, arm->rhs);
    }
    if (e->b)
      jc_fv(fv, bound, e->b);
    return;
  case JE_LET1:
    jc_fv(fv, bound, e->a);
    b = (struct jc_vars){ bound, e->var };
    jc_fv(fv, &b, e->b);
    return;
  case JE_LETREC:
    b = (struct jc_vars){ bound, e->var };
    jc_fv(fv, &b, e->a);
    return;
  default:
    return;
  }
}

/* Replace the variable v by repl. */
static struct jc_exp *
jc_subst(int v, struct jc_exp *repl, struct jc_exp *e)
{
  struct jc_exp *r;
  switch (e->kind) {
  case JE_VAR:
    return e->var == v ? repl : e;
  case JE_LAM:
    if (e->var == v)
      return e;
    r = jc_exp(JE_LAM);
    r->var = e->var;
    r->a = jc_subst(v, repl, e->a);
    return r;
  case JE_APP:
    r = jc_subst(v, repl, e->a);
    return jc_app(r, jc_subst(v, repl, e->b));
  case JE_CASE:
    r = jc_exp(JE_CASE);
    r->node = e->node;
    r->a = jc_subst(v, repl, e->a);
    r->narms = e->narms;
    r->arms = jc_alloc((size_t)(e->narms + 1) * sizeof(struct jc_arm));
    for (int j = 0; j < e->narms; j++) {
      bool bound = false;
      r->arms[j] = e->arms[j];
      for (int i = 0; i < e->arms[j].n; i++)
        bound |= e->arms[j].vars[i] == v;
      if (!bound)
        r->arms[j].rhs = jc_subst(v, repl, e->arms[j].rhs);
    }
    r->b = e->b ? jc_subst(v, repl, e->b) : 0;
    return r;
  case JE_LET1:
    r = jc_subst(v, repl, e->a);
    return jc_let(JE_LET1, e->var, r, e->var == v ? e->b : jc_subst(v, repl, e->b));
  case JE_LETREC:
    return e->var == v ? e : jc_let(JE_LETREC, e->var, jc_subst(v, repl, e->a), 0);
  default:
    return e;
  }
}

/*****************************************************************************/
/* The commuting conversion.
 *
 * A case, a let, or a seq that is the scrutinee of a case is not in tail
 * position, so the lambda lifting makes a function of it, and the case calls
 * it by building a thunk for the evaluator.  Here the outer case moves into
 * the inner expression instead, which leaves both in tail position:
 *   case (case s of p -> r; ...) of alts  =>  case s of p -> case r of alts; ...
 *   case (let v = a in b) of alts         =>  let v = a in case b of alts
 *   case (seq a b) of alts                =>  seq a (case b of alts)
 * and a case of a constructor is the alternative for it:
 *   case C a ... of ...; C v ... -> r     =>  r, with v ... bound to a ...
 *
 * The first rule has the alternatives once for each arm of the inner case,
 * and the last rule then takes one of them where the arm is a constructor.
 * It is used only if that leaves no expression in two places, except for
 * atoms: an alternative that is not an atom has to be used by at most one
 * arm.  E.g., if x > 0 && x < 10 then a else b is
 *   case (case x > 0 of False -> False; True -> x < 10) of False -> b; True -> a
 * which becomes
 *   case x > 0 of False -> b; True -> case x < 10 of False -> b; True -> a
 * if b is an atom.  If it is not, the expression stays as it is.  (To share
 * b between the two arms takes a join point, which there is none of.) */

static long jc_ncc;             /* the number of times a rule has been used */

/* Is e a constructor with all its fields? */
static bool
jc_is_con_app(struct jc_exp *e, int *k, int *n, struct jc_exp ***args)
{
  int na;
  struct jc_exp *h = jc_head(e, &na);
  if (h->kind != JE_CON)
    return false;
  get_CON_info(h->node, k, n);
  if (na != *n)
    return false;
  *args = jc_args(e, na, 0);
  return true;
}

/* The alternative of the case c for constructor k with n fields: the number
 * of an arm, narms for the default, or -1 if there is none. */
static int
jc_alt_of(struct jc_exp *c, int k, int n)
{
  for (int j = 0; j < c->narms; j++)
    if (c->arms[j].k == k)
      return c->arms[j].n == n ? j : -1;
  return c->b ? c->narms : -1;
}

static void jc_cc_uses(struct jc_exp *s, struct jc_exp *c, int *uses);

/* Can the case c move into the arms of the case s?  uses gets the number of
 * times each alternative of c is used then. */
static bool
jc_cc_commutes(struct jc_exp *s, struct jc_exp *c, int *uses)
{
  for (int j = 0; j < s->narms; j++)
    jc_cc_uses(s->arms[j].rhs, c, uses);
  if (s->b)
    jc_cc_uses(s->b, c, uses);
  for (int j = 0; j < c->narms; j++)
    if (uses[j] > 1 && !jc_is_atom(c->arms[j].rhs))
      return false;
  return !(c->b && uses[c->narms] > 1 && !jc_is_atom(c->b));
}

/* Add the number of times that case s of the alternatives of c uses each of
 * them, after the conversion. */
static void
jc_cc_uses(struct jc_exp *s, struct jc_exp *c, int *uses)
{
  int k, n, j;
  struct jc_exp **args, *a, *b;
  enum node_tag op;
  if (jc_is_con_app(s, &k, &n, &args) && (j = jc_alt_of(c, k, n)) >= 0) {
    uses[j]++;
    return;
  }
  if (s->kind == JE_LET1) {
    jc_cc_uses(s->b, c, uses);
    return;
  }
  if (jc_prim2(s, &op, &a, &b) && op == T_SEQ) {
    jc_cc_uses(b, c, uses);
    return;
  }
  if (s->kind == JE_CASE) {
    int *u = jc_alloc((size_t)(c->narms + 1) * sizeof(int));
    if (jc_cc_commutes(s, c, u)) {
      for (j = 0; j <= c->narms; j++)
        uses[j] += u[j];
      return;
    }
  }
  /* The case stays here, with all its alternatives. */
  for (j = 0; j <= c->narms; j++)
    uses[j]++;
}

/* case s of the alternatives of c.  Both are converted already. */
static struct jc_exp *
jc_case_of(struct jc_exp *s, struct jc_exp *c)
{
  int k, n, j;
  struct jc_exp **args, *a, *b, *r;
  enum node_tag op;
  if (jc_is_con_app(s, &k, &n, &args) && (j = jc_alt_of(c, k, n)) >= 0) {
    jc_ncc++;
    if (j == c->narms)
      return c->b;
    struct jc_arm *arm = &c->arms[j];
    r = arm->rhs;
    for (int i = n; i-- > 0; )
      r = jc_is_atom(args[i]) ? jc_subst(arm->vars[i], args[i], r) : jc_let(JE_LET1, arm->vars[i], args[i], r);
    return r;
  }
  if (s->kind == JE_LET1) {
    jc_ncc++;
    return jc_let(JE_LET1, s->var, s->a, jc_case_of(s->b, c));
  }
  if (jc_prim2(s, &op, &a, &b) && op == T_SEQ) {
    jc_ncc++;
    return jc_app(jc_app(s->a->a, a), jc_case_of(b, c));
  }
  if (s->kind == JE_CASE && jc_cc_commutes(s, c, jc_alloc((size_t)(c->narms + 1) * sizeof(int)))) {
    jc_ncc++;
    r = jc_exp(JE_CASE);
    *r = *s;
    r->arms = jc_alloc((size_t)(s->narms + 1) * sizeof(struct jc_arm));
    for (j = 0; j < s->narms; j++) {
      r->arms[j] = s->arms[j];
      r->arms[j].rhs = jc_case_of(s->arms[j].rhs, c);
    }
    r->b = s->b ? jc_case_of(s->b, c) : 0;
    return r;
  }
  r = jc_exp(JE_CASE);
  *r = *c;
  r->a = s;
  return r;
}

/* Known-constructor environment for eliminating redundant nested cases on the
 * same variable (e.g. repeated record/array unpacking under an outer case).
 * k < 0 is a shadowing barrier when a variable is rebound. */
struct jc_known {
  struct jc_known *next;
  int var;
  int k, n;
  int *vars;
};

static struct jc_known *
jc_known_lookup(struct jc_known *kn, int var)
{
  for (struct jc_known *p = kn; p; p = p->next) {
    if (p->var == var) {
      if (p->k < 0)
        return 0;
      /* Ensure none of the recorded field vars was shadowed between p and kn. */
      for (int i = 0; i < p->n; i++) {
        for (struct jc_known *q = kn; q != p; q = q->next)
          if (q->var == p->vars[i])
            return 0;
      }
      return p;
    }
  }
  return 0;
}

static bool
jc_arm_captures(struct jc_arm *arm, struct jc_exp *e)
{
  for (int i = 0; i < arm->n; i++)
    if (jc_has_fv(e, arm->vars[i]))
      return true;
  return false;
}

/* Count free occurrences of v in e (capped at 2).  Returns 2 (do not inline)
 * if v appears inside a JE_LETREC or under a binder that captures a free
 * variable of repl. */
static int
jc_lam_uses(int v, struct jc_exp *e, struct jc_exp *repl)
{
  switch (e->kind) {
  case JE_VAR:
    return e->var == v ? 1 : 0;
  case JE_APP: {
    int n = jc_lam_uses(v, e->a, repl);
    if (n >= 2)
      return 2;
    return n + jc_lam_uses(v, e->b, repl);
  }
  case JE_LAM:
    if (e->var == v)
      return 0;
    if (!jc_has_fv(e->a, v))
      return 0;
    if (jc_has_fv(repl, e->var))
      return 2;
    return jc_lam_uses(v, e->a, repl);
  case JE_CASE: {
    int n = jc_lam_uses(v, e->a, repl);
    if (n >= 2)
      return 2;
    for (int j = 0; j < e->narms; j++) {
      struct jc_arm *arm = &e->arms[j];
      bool bound = false;
      for (int i = 0; i < arm->n; i++)
        bound |= arm->vars[i] == v;
      if (bound || !jc_has_fv(arm->rhs, v))
        continue;
      if (jc_arm_captures(arm, repl))
        return 2;
      n += jc_lam_uses(v, arm->rhs, repl);
      if (n >= 2)
        return 2;
    }
    if (e->b)
      n += jc_lam_uses(v, e->b, repl);
    return n >= 2 ? 2 : n;
  }
  case JE_LET1: {
    int n = jc_lam_uses(v, e->a, repl);
    if (n >= 2)
      return 2;
    if (e->var == v || !jc_has_fv(e->b, v))
      return n;
    if (jc_has_fv(repl, e->var))
      return 2;
    n += jc_lam_uses(v, e->b, repl);
    return n >= 2 ? 2 : n;
  }
  case JE_LETREC:
    return (e->var != v && jc_has_fv(e->a, v)) ? 2 : 0;
  default:
    return 0;
  }
}

/* Apply f to arg during commuting conversion:
 *   seq v v                        =>  v
 *   seq (let v = a in b) arg       =>  let v = a in seq b arg    (v not free in arg)
 *   seq (seq a b) arg              =>  seq a (seq b arg)
 *   (seq a b) arg                  =>  seq a (b arg)
 *   (let v = a in b) arg           =>  let v = a in (b arg)      (v not free in arg)
 *   (case s of C v... -> b) arg    =>  case s of C v... -> b arg (1-arm, no capture)
 *   (case s of alts) atom          =>  case s of alts @ atom     (no capture)
 *   (A.read/A.write ... (\r w -> b)) arg => A.read/A.write ... (\r w -> b arg)
 *   (\ v -> b) arg                 =>  b[arg/v] or let v = arg in b */
static struct jc_exp *
jc_app_cc(struct jc_exp *f, struct jc_exp *arg)
{
  enum node_tag op;
  struct jc_exp *sa, *sb;
  if (f->kind == JE_APP && f->a->kind == JE_PRIM && jc_tag(f->a) == T_SEQ) {
    if (f->b->kind == JE_VAR && arg->kind == JE_VAR && f->b->var == arg->var) {
      jc_ncc++;
      return arg;
    }
    if (f->b->kind == JE_LET1 && !jc_has_fv(arg, f->b->var)) {
      jc_ncc++;
      return jc_let(JE_LET1, f->b->var, f->b->a, jc_app_cc(jc_app(f->a, f->b->b), arg));
    }
    if (jc_prim2(f->b, &op, &sa, &sb) && op == T_SEQ) {
      jc_ncc++;
      return jc_app(jc_app(f->a, sa), jc_app_cc(jc_app(f->a, sb), arg));
    }
  }
  if (jc_prim2(f, &op, &sa, &sb) && op == T_SEQ) {
    jc_ncc++;
    return jc_app(jc_app(f->a->a, sa), jc_app_cc(sb, arg));
  }
  if (f->kind == JE_LET1 && !jc_has_fv(arg, f->var)) {
    jc_ncc++;
    return jc_let(JE_LET1, f->var, f->a, jc_app_cc(f->b, arg));
  }
  if (f->kind == JE_CASE && ((f->narms == 1 && !f->b) || jc_is_atom(arg))) {
    bool captures = false;
    for (int j = 0; j < f->narms && !captures; j++)
      captures = jc_arm_captures(&f->arms[j], arg);
    if (!captures) {
      jc_ncc++;
      struct jc_exp *r = jc_exp(JE_CASE);
      *r = *f;
      r->arms = jc_alloc((size_t)(f->narms + 1) * sizeof(struct jc_arm));
      for (int j = 0; j < f->narms; j++) {
        r->arms[j] = f->arms[j];
        r->arms[j].rhs = jc_app_cc(f->arms[j].rhs, arg);
      }
      r->b = f->b ? jc_app_cc(f->b, arg) : 0;
      return r;
    }
  }
  struct jc_arr_io am;
  if (jc_match_arr_io(f, &am) && am.nlams == 2 &&
      !jc_has_fv(arg, am.res_var) && !jc_has_fv(arg, am.w_var)) {
    jc_ncc++;
    struct jc_exp *lam2 = jc_exp(JE_LAM);
    lam2->var = am.w_var;
    lam2->a = jc_app_cc(am.body, arg);
    struct jc_exp *lam1 = jc_exp(JE_LAM);
    lam1->var = am.res_var;
    lam1->a = lam2;
    return jc_rebuild_arr_io(&am, am.arr, am.idx, am.val, am.world, lam1);
  }
  if (f->kind == JE_LAM) {
    jc_ncc++;
    if (jc_is_atom(arg) || (arg->kind == JE_LAM && jc_lam_uses(f->var, f->a, arg) <= 1))
      return jc_subst(f->var, arg, f->a);
    return jc_let(JE_LET1, f->var, arg, f->a);
  }
  return jc_app(f, arg);
}

/* Commute let/seq/small-case out of the index of IO.performIO (A.read/BS.read arr idx)
 * when arr is an atom, avoiding lifting the index computation into a thunk. */
static struct jc_exp *
jc_pio_read_of(struct jc_exp *pio, struct jc_exp *inner_f, struct jc_exp *arr, struct jc_exp *idx)
{
  enum node_tag op;
  struct jc_exp *sa, *sb;
  if (idx->kind == JE_LET1 && !jc_has_fv(arr, idx->var)) {
    jc_ncc++;
    return jc_let(JE_LET1, idx->var, idx->a, jc_pio_read_of(pio, inner_f, arr, idx->b));
  }
  if (jc_prim2(idx, &op, &sa, &sb) && op == T_SEQ) {
    jc_ncc++;
    return jc_app(jc_app(idx->a->a, sa), jc_pio_read_of(pio, inner_f, arr, sb));
  }
  if (idx->kind == JE_CASE && idx->narms <= 4) {
    bool captures = false;
    for (int j = 0; j < idx->narms && !captures; j++)
      captures = jc_arm_captures(&idx->arms[j], arr);
    if (!captures) {
      jc_ncc++;
      struct jc_exp *r = jc_exp(JE_CASE);
      *r = *idx;
      r->arms = jc_alloc((size_t)(idx->narms + 1) * sizeof(struct jc_arm));
      for (int j = 0; j < idx->narms; j++) {
        r->arms[j] = idx->arms[j];
        r->arms[j].rhs = jc_pio_read_of(pio, inner_f, arr, idx->arms[j].rhs);
      }
      r->b = idx->b ? jc_pio_read_of(pio, inner_f, arr, idx->b) : 0;
      return r;
    }
  }
  return jc_app(pio, jc_app(inner_f, idx));
}

/* The expression with its cases converted, innermost first, eliminating
 * redundant nested cases on variables whose constructor is already known. */
static struct jc_exp *
jc_cc_kn(struct jc_exp *e, struct jc_known *kn)
{
  struct jc_exp *r;
  switch (e->kind) {
  case JE_LAM: {
    struct jc_known mask = { kn, e->var, -1, 0, 0 };
    r = jc_exp(JE_LAM);
    r->var = e->var;
    r->a = jc_cc_kn(e->a, &mask);
    return r;
  }
  case JE_APP: {
    r = jc_cc_kn(e->a, kn);
    r = jc_app_cc(r, jc_cc_kn(e->b, kn));
    /* Normalize 1-lambda continuation (\res -> body) of A.read/A.write to
     * (\res w' -> body w') so world application commutes into body. */
    struct jc_arr_io am;
    if (jc_match_arr_io(r, &am) && am.nlams == 1) {
      jc_ncc++;
      int wv = jc_fresh(1);
      struct jc_exp *b2 = jc_app_cc(am.body, jc_var(wv));
      struct jc_exp *lam2 = jc_exp(JE_LAM);
      lam2->var = wv;
      lam2->a = b2;
      struct jc_exp *lam1 = jc_exp(JE_LAM);
      lam1->var = am.res_var;
      lam1->a = lam2;
      return jc_rebuild_arr_io(&am, am.arr, am.idx, am.val, am.world, lam1);
    }
    struct jc_pio_read pr;
    if (jc_match_pio_read(r, &pr) && jc_is_atom(pr.arr)) {
      enum node_tag sop;
      struct jc_exp *sa, *sb;
      if (pr.idx->kind == JE_LET1 || pr.idx->kind == JE_CASE ||
          (jc_prim2(pr.idx, &sop, &sa, &sb) && sop == T_SEQ))
        return jc_pio_read_of(r->a, r->b->a, pr.arr, pr.idx);
    }
    return r;
  }
  case JE_CASE: {
    struct jc_exp *s = jc_cc_kn(e->a, kn);
    if (s->kind == JE_VAR) {
      struct jc_known *k = jc_known_lookup(kn, s->var);
      int j;
      if (k && (j = jc_alt_of(e, k->k, k->n)) >= 0) {
        jc_ncc++;
        if (j == e->narms)
          return jc_cc_kn(e->b, kn);
        struct jc_arm *arm = &e->arms[j];
        r = arm->rhs;
        for (int i = arm->n; i-- > 0; )
          r = jc_subst(arm->vars[i], jc_var(k->vars[i]), r);
        return jc_cc_kn(r, kn);
      }
    }
    r = jc_exp(JE_CASE);
    *r = *e;
    r->arms = jc_alloc((size_t)(e->narms + 1) * sizeof(struct jc_arm));
    for (int j = 0; j < e->narms; j++) {
      r->arms[j] = e->arms[j];
      if (s->kind == JE_VAR) {
        struct jc_known kn1 = { kn, s->var, e->arms[j].k, e->arms[j].n, e->arms[j].vars };
        r->arms[j].rhs = jc_cc_kn(e->arms[j].rhs, &kn1);
      } else {
        r->arms[j].rhs = jc_cc_kn(e->arms[j].rhs, kn);
      }
    }
    r->b = e->b ? jc_cc_kn(e->b, kn) : 0;
    return jc_case_of(s, r);
  }
  case JE_LET1: {
    r = jc_cc_kn(e->a, kn);
    struct jc_known mask = { kn, e->var, -1, 0, 0 };
    struct jc_exp *b = jc_cc_kn(e->b, &mask);
    if (b->kind == JE_VAR && b->var == e->var) {
      jc_ncc++;
      return r;
    }
    if (!jc_has_fv(b, e->var)) {
      jc_ncc++;
      return b;
    }
    enum node_tag op;
    struct jc_exp *sa, *sb, *ba, *bb;
    if (jc_prim2(b, &op, &ba, &bb) && op == T_SEQ &&
        ba->kind == JE_VAR && ba->var == e->var) {
      if (r->kind == JE_LET1 && !jc_has_fv(b, r->var)) {
        jc_ncc++;
        return jc_let(JE_LET1, r->var, r->a, jc_cc_kn(jc_let(JE_LET1, e->var, r->b, b), kn));
      }
      if (jc_prim2(r, &op, &sa, &sb) && op == T_SEQ) {
        jc_ncc++;
        return jc_app(jc_app(r->a->a, sa), jc_cc_kn(jc_let(JE_LET1, e->var, sb, b), kn));
      }
    }
    return jc_let(JE_LET1, e->var, r, b);
  }
  case JE_LETREC: {
    struct jc_known mask = { kn, e->var, -1, 0, 0 };
    return jc_let(JE_LETREC, e->var, jc_cc_kn(e->a, &mask), 0);
  }
  default:
    return e;
  }
}

static struct jc_exp *
jc_cc(struct jc_exp *e)
{
  for (int iter = 0; iter < 4; iter++) {
    long prev = jc_ncc;
    e = jc_cc_kn(e, 0);
    if (jc_ncc == prev)
      break;
  }
  return e;
}

/*****************************************************************************/
/* The graph of a function that the lambda lifting makes.
 *
 * Compiled code has the graph that it was compiled from, jd_orig: it is what
 * is serialized, since the code is not, and what the extraction of a
 * function that uses the code looks through.  A lifted function is a piece
 * of a lambda expression with its free variables as parameters, and no node
 * of the graph is that function, since a graph has no variables.  So its
 * graph is made here, by bracket abstraction, from the lambda expression
 * that its code is generated from, the one that +RTS -dj prints.  Like the
 * code, the graph refers to the code of the functions that were lifted out
 * of it, and each of those has its own graph.
 * This is MicroHs.Abstract with only the rules for K, I, B, C, S', and C'.
 * The other combinators of the compiler make a graph smaller, and faster in
 * the evaluator.  This graph is compiled again where it is read, and the
 * evaluator only runs it where that cannot be done. */

static struct jc_exp *
jc_comb(enum node_tag t)
{
  return jc_leaf(mk_TAG(t));
}

static bool
jc_is_comb(struct jc_exp *e, enum node_tag t)
{
  return e->kind == JE_PRIM && jc_tag(e) == t;
}

/* The x of c x, for the combinator c, or null. */
static struct jc_exp *
jc_comb_arg(struct jc_exp *e, enum node_tag t)
{
  return e->kind == JE_APP && jc_is_comb(e->a, t) ? e->b : 0;
}

static struct jc_exp *
jc_app2(enum node_tag t, struct jc_exp *x, struct jc_exp *y)
{
  return jc_app(jc_app(jc_comb(t), x), y);
}

/* S f a, which is [x] (f0 a0) for f = [x] f0 and a = [x] a0, made smaller. */
static struct jc_exp *
jc_abs_app(struct jc_exp *f, struct jc_exp *a)
{
  struct jc_exp *kf = jc_comb_arg(f, T_K), *ka = jc_comb_arg(a, T_K);
  if (jc_is_comb(f, T_K))
    return jc_comb(T_I);                                    /* S K a           = I */
  if (kf && ka)
    return jc_app(jc_comb(T_K), jc_app(kf, ka));            /* S (K f) (K a)   = K (f a) */
  if (kf && jc_is_comb(a, T_I))
    return kf;                                              /* S (K f) I       = f */
  if (kf)
    return jc_is_comb(kf, T_I) ? a : jc_app2(T_B, kf, a);   /* S (K f) a       = B f a, and B I a = a */
  struct jc_exp *p = f->kind == JE_APP ? jc_comb_arg(f->a, T_B) : 0; /* f = B p q */
  if (ka)
    return p ? jc_app(jc_app2(T_CC, p, f->b), ka)           /* S (B p q) (K a) = C' p q a */
             : jc_app2(T_C, f, ka);                         /* S f (K a)       = C f a */
  return p ? jc_app(jc_app2(T_SS, p, f->b), a)              /* S (B p q) a     = S' p q a */
           : jc_app2(T_S, f, a);
}

/* [x] e, for an expression of applications. */
static struct jc_exp *
jc_abs(int x, struct jc_exp *e)
{
  if (e->kind == JE_VAR && e->var == x)
    return jc_comb(T_I);
  if (e->kind != JE_APP)
    return jc_app(jc_comb(T_K), e);
  struct jc_exp *f = jc_abs(x, e->a);
  struct jc_exp *a = jc_abs(x, e->b);
  /* Most of the time x is not in e.  Then it is K e, with e as it is. */
  if (jc_comb_arg(f, T_K) == e->a && jc_comb_arg(a, T_K) == e->b)
    return jc_app(jc_comb(T_K), e);
  return jc_abs_app(f, a);
}

/* The expression as applications: without lambda, case, and let. */
static struct jc_exp *
jc_combs(struct jc_exp *e)
{
  struct jc_exp *r;
  switch (e->kind) {
  case JE_APP:
    r = jc_combs(e->a);
    return jc_app(r, jc_combs(e->b));
  case JE_LAM:
    return jc_abs(e->var, jc_combs(e->a));
  case JE_LET1:
    /* let v = a in b  is  (\ v -> b) a */
    r = jc_abs(e->var, jc_combs(e->b));
    return jc_app(r, jc_combs(e->a));
  case JE_LETREC:
    /* let v = a in v  is  Y (\ v -> a) */
    return jc_app(jc_comb(T_Y), jc_abs(e->var, jc_combs(e->a)));
  case JE_CASE:
    /* The case combinator, the default if there is one, the arms, and the scrutinee. */
    r = jc_leaf(e->node);
    if (e->b)
      r = jc_app(r, jc_combs(e->b));
    for (int j = 0; j < e->narms; j++) {
      struct jc_arm *arm = &e->arms[j];
      struct jc_exp *f = jc_combs(arm->rhs);
      for (int i = arm->n; i-- > 0; )
        f = jc_abs(arm->vars[i], f);
      r = jc_app(r, f);
    }
    return jc_app(r, jc_combs(e->a));
  default:
    return e;
  }
}

/* The number of application nodes of the graph of the expression. */
static int
jc_graph_size(struct jc_exp *e)
{
  int n = 0;
  for (; e->kind == JE_APP; e = e->a)
    n += 1 + jc_graph_size(e->b);
  return n;
}

/* The graph of an expression of applications.  A variable that is left is a
 * reference: to a node of the extracted code, or to a lifted function. */
static NODEPTR
jc_graph_node(struct jc_env *env, struct jc_exp *e)
{
  if (e->kind == JE_APP) {
    NODEPTR f = jc_graph_node(env, e->a);
    NODEPTR a = jc_graph_node(env, e->b);
    return new_ap(jc_eng, f, a);
  }
  if (e->kind == JE_VAR) {
    struct jc_env *b = jc_lookup(env, e->var);
    if (!b || b->kind != JN_REF)
      jc_fail("a lifted function has a free variable");
    return b->ref;
  }
  return e->node;
}

/* The graph of the function. */
static NODEPTR
jc_graph(struct jc_env *env, struct jc_exp *e)
{
  e = jc_combs(e);
  jc_nodes += jc_graph_size(e);
  if (jc_nodes > JC_MAX_NODES)
    jc_fail("too many nodes");
  return jc_graph_node(env, e);
}

static struct jc_exp *jc_lift_nontail(struct jc_lift *st, struct jc_vars *bound, struct jc_exp *e);

/* Make the expression a function of its free variables, and return a call of it.
 * For let v = d in v the function is recursive instead, and v is a call of it. */
static struct jc_exp *
jc_lift_helper(struct jc_lift *st, struct jc_vars *bound, struct jc_exp *e)
{
  struct jc_fvs fv = { 0, 0, 0, bound };
  jc_fv(&fv, 0, e);
  int name = JC_MKVAR(JV_LIFT, st->n);
  struct jc_exp *call = jc_app_vars(jc_var(name), fv.vars, fv.n);
  bool rec = e->kind == JE_LETREC;
  struct jc_exp *lifted = jc_lams(fv.vars, fv.n, rec ? jc_subst(e->var, call, e->a) : e);
  int n = st->n + 1;
  NODEPTR fun = jc_lifted_fun(st->env, &n, rec ? name : JC_NOVAR, NIL_NODEPTR, lifted, name);
  st->env = jc_bind_ref(st->env, name, fun);
  st->n = n;
  return call;
}

static struct jc_exp *
jc_lift_tail(struct jc_lift *st, struct jc_vars *bound, struct jc_exp *e)
{
  struct jc_exp *r, *x;
  switch (e->kind) {
  case JE_CASE:
    r = jc_exp(JE_CASE);
    r->node = e->node;
    r->a = jc_lift_nontail(st, bound, e->a);
    r->narms = e->narms;
    r->arms = jc_alloc((size_t)(e->narms + 1) * sizeof(struct jc_arm));
    for (int j = 0; j < e->narms; j++) {
      struct jc_arm *arm = &e->arms[j];
      struct jc_vars *bs = jc_alloc((size_t)(arm->n + 1) * sizeof(struct jc_vars));
      struct jc_vars *bb = bound;
      for (int i = 0; i < arm->n; i++) {
        bs[i] = (struct jc_vars){ bb, arm->vars[i] };
        bb = &bs[i];
      }
      r->arms[j] = *arm;
      r->arms[j].rhs = jc_lift_tail(st, bb, arm->rhs);
    }
    r->b = e->b ? jc_lift_tail(st, bound, e->b) : 0;
    return r;
  case JE_LET1: {
    struct jc_vars b = { bound, e->var };
    x = jc_is_join_let(e) ? jc_lift_tail(st, bound, e->a) : jc_lift_nontail(st, bound, e->a);
    return jc_let(JE_LET1, e->var, x, jc_lift_tail(st, &b, e->b));
  }
  case JE_LAM:
    return jc_lift_helper(st, bound, e);
  case JE_APP: {
    /* seq a b has b in tail position too (see jc_tail), so a case or a let
     * there is not a function of its own. */
    enum node_tag op;
    struct jc_exp *a, *b;
    if (jc_prim2(e, &op, &a, &b) && op == T_SEQ) {
      x = jc_lift_nontail(st, bound, a);
      return jc_app(jc_app(e->a->a, x), jc_lift_tail(st, bound, b));
    }
    struct jc_arr_io am;
    if (jc_match_arr_io(e, &am)) {
      struct jc_exp *arr   = jc_lift_nontail(st, bound, am.arr);
      struct jc_exp *idx   = jc_lift_nontail(st, bound, am.idx);
      struct jc_exp *val   = am.val ? jc_lift_nontail(st, bound, am.val) : 0;
      struct jc_exp *world = jc_lift_nontail(st, bound, am.world);
      struct jc_exp *cont;
      if (am.nlams == 2) {
        struct jc_vars b1 = { bound, am.res_var };
        struct jc_vars b2 = { &b1, am.w_var };
        struct jc_exp *body = jc_lift_tail(st, &b2, am.body);
        struct jc_exp *lam2 = jc_exp(JE_LAM);
        lam2->var = am.w_var;
        lam2->a = body;
        struct jc_exp *lam1 = jc_exp(JE_LAM);
        lam1->var = am.res_var;
        lam1->a = lam2;
        cont = lam1;
      } else if (am.nlams == 1) {
        struct jc_vars b1 = { bound, am.res_var };
        struct jc_exp *body = jc_lift_nontail(st, &b1, am.body);
        struct jc_exp *lam1 = jc_exp(JE_LAM);
        lam1->var = am.res_var;
        lam1->a = body;
        cont = lam1;
      } else {
        cont = jc_lift_nontail(st, bound, am.cont);
      }
      return jc_rebuild_arr_io(&am, arr, idx, val, world, cont);
    }
    return jc_lift_nontail(st, bound, e);
  }
  default:
    return jc_lift_nontail(st, bound, e);
  }
}

static struct jc_exp *
jc_lift_nontail(struct jc_lift *st, struct jc_vars *bound, struct jc_exp *e)
{
  struct jc_exp *x;
  switch (e->kind) {
  case JE_APP:
    x = jc_lift_nontail(st, bound, e->a);
    return jc_app(x, jc_lift_nontail(st, bound, e->b));
  case JE_FFI: {
    int name = JC_MKVAR(JV_FFI, st->n++);
    st->env = jc_bind_ref(st->env, name, e->node);
    return jc_var(name);
  }
  case JE_LAM: case JE_CASE: case JE_LET1: case JE_LETREC:
    return jc_lift_helper(st, bound, e);
  default:
    return e;
  }
}

/* A function that is used before it is compiled, i.e., a definition, is a
 * stub that enters its reference 0, which is set when it is compiled.
 * When arity > 0 (the target has parameters and will never overwrite itself),
 * jump straight to its JIT code (also callable via TAIL_JIT); otherwise (an
 * arity-0 thunk that overwrites itself on first evaluation), enter via JH_TOP. */
static NODEPTR
jc_mkstub(int arity)
{
  memset(&jc_cg, 0, sizeof jc_cg);
  jc_cg.yield_lbl = -1;
  jc_cg.r0_var = JC_NOVAR;
  jc_emit_a(JB_FORWARD, arity > 0 ? 1 : 0);
  if (arity == 0)
    jc_emit_a(JB_TAIL_JUMP, JH_TOP);
  uint8_t *code;
  int nbytes = jc_assemble(jc_cg.code.head, &code);
  NODEPTR init = combI;
  return jc_mkjit(code, nbytes, arity, 1, &init, NIL_NODEPTR);
}

static bool
jc_has_fv(struct jc_exp *e, int var)
{
  struct jc_vars outer = { 0, var };
  struct jc_fvs fv = { 0, 0, 0, &outer };
  jc_fv(&fv, 0, e);
  return fv.n > 0;
}

/* Does any subexpression of e that jc_lift_tail/jc_lift_nontail will lift
 * have var free? */
static bool
jc_lifted_uses(struct jc_exp *e, int var, bool tail)
{
  enum node_tag op;
  struct jc_exp *a, *b;
  if (!tail) {
    switch (e->kind) {
    case JE_APP:
      return jc_lifted_uses(e->a, var, false) || jc_lifted_uses(e->b, var, false);
    case JE_LAM: case JE_CASE: case JE_LET1: case JE_LETREC:
      return jc_has_fv(e, var);
    default:
      return false;
    }
  }
  switch (e->kind) {
  case JE_CASE:
    if (jc_lifted_uses(e->a, var, false))
      return true;
    for (int j = 0; j < e->narms; j++)
      if (jc_lifted_uses(e->arms[j].rhs, var, true))
        return true;
    return e->b && jc_lifted_uses(e->b, var, true);
  case JE_LET1:
    return jc_lifted_uses(e->a, var, jc_is_join_let(e)) || (e->var != var && jc_lifted_uses(e->b, var, true));
  case JE_LAM:
    return jc_has_fv(e, var);
  case JE_APP: {
    if (jc_prim2(e, &op, &a, &b) && op == T_SEQ)
      return jc_lifted_uses(a, var, false) || jc_lifted_uses(b, var, true);
    struct jc_arr_io am;
    if (jc_match_arr_io(e, &am)) {
      if (jc_lifted_uses(am.arr, var, false) || jc_lifted_uses(am.idx, var, false) ||
          (am.val && jc_lifted_uses(am.val, var, false)) || jc_lifted_uses(am.world, var, false))
        return true;
      if (am.nlams == 2)
        return am.res_var != var && am.w_var != var && jc_lifted_uses(am.body, var, true);
      if (am.nlams == 1)
        return am.res_var != var && jc_lifted_uses(am.body, var, false);
      return jc_lifted_uses(am.cont, var, false);
    }
    return jc_lifted_uses(e, var, false);
  }
  default:
    return jc_lifted_uses(e, var, false);
  }
}

/* Lambda lift and compile a function.  next_id is the number of the next
 * lifted function.  orig is the node that the function was extracted from;
 * a lifted function has none, and gets a graph here. */
static NODEPTR
jc_lifted_fun(struct jc_env *base_env, int *next_id, int self, NODEPTR orig, struct jc_exp *expr, int name)
{
  struct jc_exp *body;
  int arity = jc_peel_lams(expr, &body);
  int *params = jc_params(expr, arity);
  struct jc_vars *bound = 0;
  for (int i = 0; i < arity; i++) {
    struct jc_vars *b = jc_alloc(sizeof(struct jc_vars));
    *b = (struct jc_vars){ bound, params[i] };
    bound = b;
  }
  struct jc_lift st = { base_env, *next_id };
  NODEPTR local_stub = NIL_NODEPTR;
  if (self != JC_NOVAR) {
    if (arity > 0) {
      /* Give lifted helpers that call self a direct stub reference instead of
       * passing self as a runtime parameter, so they can use TAIL_JIT and
       * avoid an extra application cell per closure. */
      struct jc_env *sb = jc_lookup(base_env, self);
      if (!(sb && sb->kind == JN_REF) && jc_lifted_uses(body, self, true)) {
        local_stub = jc_mkstub(arity);
        st.env = jc_bind_ref(st.env, self, local_stub);
      }
    } else {
      struct jc_vars *b = jc_alloc(sizeof(struct jc_vars));
      *b = (struct jc_vars){ bound, self };
      bound = b;
    }
  }
  body = jc_lift_tail(&st, bound, body);
  *next_id = st.n;
  expr = jc_lams(params, arity, body);
  if (is_NIL(orig)) {
    /* A function that uses itself is let self = function in self, i.e., Y.
     * (A graph with the cycle already in it, as Y makes it when it is run,
     * is compiled to better code where it is read, since it has no redex
     * for the code to call the evaluator for.  But +RTS -j did worse with
     * it: at a threshold of 2 a compile of the compiler took 5% more
     * instructions in 5 of 8 runs, and with Y in 1 of 8, as without the
     * graphs.  Why is not known.) */
    orig = jc_graph(st.env, (self != JC_NOVAR && jc_has_fv(expr, self)) ?
                            jc_let(JE_LETREC, self, expr, 0) : expr);
  }
  NODEPTR fn = jc_fun(st.env, self, expr, orig, name);
  if (!is_NIL(local_stub))
    JIT(local_stub)->jd_refs[0] = JIT(local_stub)->jd_orig = fn;
  return fn;
}

/*****************************************************************************/
/* Compiling the extracted code. */

/* Print the extracted code: the definitions and the expression. */
static void
jc_pp_prog(const char *what, struct jc_def *defs, int ndefs, struct jc_exp *e)
{
  fprintf(stderr, "=== JIT %s ===\n", what);
  for (int i = 0; i < ndefs; i++) {
    fprintf(stderr, "%s =\n", jc_varname(defs[i].var));
    jc_pp_tail(stderr, defs[i].exp, 2);
  }
  jc_pp_tail(stderr, e, 0);
}

/* A strict constructor wrapper: \p0..p{k-1} -> seq p_i (... (C a0..a{n-1}))
 * where each constructor field is a parameter (used at most once) or a
 * constant (literal/constructor).  Beta-reducing saturated calls in strict
 * contexts avoids allocating a call spine + wrapper call + redundant seqs. */
struct jc_con_wrap {
  int var;
  int arity;
  int *params;
  int nseqs;
  int *seq_idx;                 /* param index (0..arity-1) for each seq, in order */
  NODEPTR con;
  int cn;
  struct jc_exp **cargs;
};

static bool
jc_match_con_wrap(struct jc_def *d, struct jc_con_wrap *w)
{
  struct jc_exp *body;
  int arity = jc_peel_lams(d->exp, &body);
  if (arity <= 0 || arity > 16 || jc_has_fv(d->exp, d->var))
    return false;
  int *params = jc_params(d->exp, arity);
  int seq_idx[32];
  int nseqs = 0;
  enum node_tag op;
  struct jc_exp *sa, *sb;
  while (jc_prim2(body, &op, &sa, &sb) && op == T_SEQ) {
    if (sa->kind == JE_LIT || sa->kind == JE_CON) {
      body = sb;
      continue;
    }
    if (sa->kind != JE_VAR || nseqs >= 32)
      return false;
    int idx = -1;
    for (int m = 0; m < arity; m++)
      if (params[m] == sa->var) {
        idx = m;
        break;
      }
    if (idx < 0)
      return false;
    seq_idx[nseqs++] = idx;
    body = sb;
  }
  int ck, cn;
  struct jc_exp **cargs;
  if (!jc_is_con_app(body, &ck, &cn, &cargs))
    return false;
  bool used[16] = { 0 };
  for (int j = 0; j < cn; j++) {
    if (cargs[j]->kind == JE_LIT || cargs[j]->kind == JE_CON)
      continue;
    if (cargs[j]->kind != JE_VAR)
      return false;
    int idx = -1;
    for (int m = 0; m < arity; m++)
      if (params[m] == cargs[j]->var) {
        idx = m;
        break;
      }
    if (idx < 0 || used[idx])
      return false;
    used[idx] = true;
  }
  w->var = d->var;
  w->arity = arity;
  w->params = params;
  w->nseqs = nseqs;
  w->seq_idx = jc_alloc((size_t)(nseqs + 1) * sizeof(int));
  for (int i = 0; i < nseqs; i++)
    w->seq_idx[i] = seq_idx[i];
  w->con = jc_head(body, &cn)->node;
  w->cn = cn;
  w->cargs = cargs;
  return true;
}

/* Beta-reduce saturated calls to strict constructor wrappers in strict contexts. */
static struct jc_exp *
jc_beta_con(struct jc_con_wrap *ws, int nws, struct jc_exp *e, bool strict_ctx)
{
  struct jc_exp *r, *a, *b;
  enum node_tag op;
  switch (e->kind) {
  case JE_LAM:
    r = jc_exp(JE_LAM);
    r->var = e->var;
    r->a = jc_beta_con(ws, nws, e->a, true);
    return r;
  case JE_LETREC:
    return jc_let(JE_LETREC, e->var, jc_beta_con(ws, nws, e->a, true), 0);
  case JE_CASE:
    r = jc_exp(JE_CASE);
    *r = *e;
    r->a = jc_beta_con(ws, nws, e->a, true);
    r->arms = jc_alloc((size_t)(e->narms + 1) * sizeof(struct jc_arm));
    for (int j = 0; j < e->narms; j++) {
      r->arms[j] = e->arms[j];
      r->arms[j].rhs = jc_beta_con(ws, nws, e->arms[j].rhs, strict_ctx);
    }
    r->b = e->b ? jc_beta_con(ws, nws, e->b, strict_ctx) : 0;
    return r;
  case JE_LET1: {
    struct jc_exp *ba, *bb;
    bool rhs_strict = jc_is_join_let(e) ||
      (jc_prim2(e->b, &op, &ba, &bb) && op == T_SEQ && ba->kind == JE_VAR && ba->var == e->var);
    a = jc_beta_con(ws, nws, e->a, rhs_strict);
    b = jc_beta_con(ws, nws, e->b, strict_ctx);
    return jc_let(JE_LET1, e->var, a, b);
  }
  case JE_APP: {
    if (jc_prim2(e, &op, &a, &b) && op == T_SEQ) {
      a = jc_beta_con(ws, nws, a, true);
      b = jc_beta_con(ws, nws, b, strict_ctx);
      return jc_app(jc_app(e->a->a, a), b);
    }
    int n;
    struct jc_exp *h = jc_head(e, &n);
    if (strict_ctx && h->kind == JE_VAR) {
      for (int wi = 0; wi < nws; wi++) {
        struct jc_con_wrap *w = &ws[wi];
        if (w->var == h->var && w->arity == n) {
          struct jc_exp **args = jc_args(e, n, 0);
          bool is_strict[16] = { 0 };
          int first_seq[16];
          for (int m = 0; m < n; m++)
            first_seq[m] = -1;
          for (int i = 0; i < w->nseqs; i++) {
            int m = w->seq_idx[i];
            is_strict[m] = true;
            if (first_seq[m] < 0)
              first_seq[m] = i;
          }
          struct jc_exp *eval_args[16];
          struct jc_exp *ref[16];
          int lvar[16];
          for (int m = 0; m < n; m++) {
            eval_args[m] = jc_beta_con(ws, nws, args[m], is_strict[m]);
            if (is_strict[m] && !jc_is_atom(eval_args[m])) {
              lvar[m] = jc_fresh(1);
              ref[m] = jc_var(lvar[m]);
            } else {
              lvar[m] = JC_NOVAR;
              ref[m] = eval_args[m];
            }
          }
          struct jc_exp *res = jc_leaf(w->con);
          for (int j = 0; j < w->cn; j++) {
            struct jc_exp *ca = w->cargs[j];
            if (ca->kind == JE_VAR) {
              for (int m = 0; m < n; m++)
                if (w->params[m] == ca->var) {
                  ca = ref[m];
                  break;
                }
            }
            res = jc_app(res, ca);
          }
          struct jc_exp *seq_comb = jc_leaf(mk_TAG(T_SEQ));
          for (int i = w->nseqs; i-- > 0; ) {
            int m = w->seq_idx[i];
            res = jc_app(jc_app(seq_comb, ref[m]), res);
            if (lvar[m] != JC_NOVAR && first_seq[m] == i)
              res = jc_let(JE_LET1, lvar[m], eval_args[m], res);
          }
          jc_ncc++;
          return res;
        }
      }
    }
    a = jc_beta_con(ws, nws, e->a, false);
    b = jc_beta_con(ws, nws, e->b, false);
    return jc_app(a, b);
  }
  default:
    return e;
  }
}

/* Compile the code that jx_extract has extracted.  Returns the compiled
 * function, or NIL if the code is not a function with parameters. */
static NODEPTR
jc_compile(void)
{
  int ndefs;
  struct jc_exp *e, *body;
  struct jc_env *env;
  struct jc_def *defs = jc_prog(&ndefs, &e, &env);
  if (jc_debug & JD_EXTRACT)
    jc_pp_prog("extracted", defs, ndefs, e);

  jc_nfresh = 1;
  jc_nred = 0;
  for (int i = 0; i < ndefs; i++)
    defs[i].exp = jc_dec(defs[i].exp);
  e = jc_dec(e);
  /* For automatic JIT (+RTS -j), skip tiny non-recursive functions: a call
   * would save about as much as entering and leaving compiled code costs, and
   * callers inline them anyway when extracted. */
  if (jc_min_work > 0 && jc_nred < jc_min_work &&
      !(e->kind == JE_VAR && ndefs > 0 && defs[0].var == e->var) &&
      e->kind != JE_LETREC && jc_peel_lams(e, &body) > 0 &&
      !jc_direct_ffi(0, body, 0, 0, 0, 0) &&
      !jc_match_pio_read(body, 0))
    jc_fail("too small");
  /* What is compiled, before the lambda lifting makes functions of its parts. */
  if (jc_debug & JD_DECOMPILE)
    jc_pp_prog("decompiled", defs, ndefs, e);
  long ncc = jc_ncc;
  /* Beta-reduce saturated calls to strict constructor wrappers in strict contexts. */
  struct jc_con_wrap *wraps = jc_alloc((size_t)(ndefs + 1) * sizeof(struct jc_con_wrap));
  int nwraps = 0;
  for (int i = 0; i < ndefs; i++) {
    if (i == 0 && e->kind == JE_VAR && defs[0].var == e->var)
      continue;
    if (jc_match_con_wrap(&defs[i], &wraps[nwraps]))
      nwraps++;
  }
  if (nwraps > 0) {
    for (int i = 0; i < ndefs; i++)
      defs[i].exp = jc_beta_con(wraps, nwraps, defs[i].exp, true);
    e = jc_beta_con(wraps, nwraps, e, true);
  }
  for (int i = 0; i < ndefs; i++)
    defs[i].exp = jc_cc(defs[i].exp);
  e = jc_cc(e);
  /* Drop any strict constructor wrapper def whose calls were all beta-reduced. */
  if (nwraps > 0) {
    int keep = 0;
    for (int i = 0; i < ndefs; i++) {
      bool is_wrap = false;
      for (int wi = 0; wi < nwraps; wi++)
        if (wraps[wi].var == defs[i].var)
          is_wrap = true;
      if (is_wrap) {
        bool used = jc_has_fv(e, defs[i].var);
        for (int j = 0; j < ndefs && !used; j++)
          if (j != i && jc_has_fv(defs[j].exp, defs[i].var))
            used = true;
        if (!used)
          continue;
      }
      defs[keep++] = defs[i];
    }
    ndefs = keep;
  }
  if ((jc_debug & JD_COMMUTE) && (jc_ncc != ncc || !(jc_debug & JD_DECOMPILE)))
    jc_pp_prog("converted", defs, ndefs, e);

  /* The function to compile: the body, or the definition that is the body. */
  int self = JC_NOVAR;
  if (e->kind == JE_VAR) {
    for (int i = 0; i < ndefs; i++) {
      if (defs[i].var == e->var) {
        self = e->var;
        e = defs[i].exp;
        break;
      }
    }
  } else if (e->kind == JE_LETREC) {
    self = e->var;
    e = e->a;
  }
  int root_arity = jc_peel_lams(e, &body);
  if (root_arity == 0)
    return NIL_NODEPTR;

  /* The other definitions can use each other, so first make a stub for each.
   * They can also use the function itself, which then needs a stub too. */
  NODEPTR self_stub = NIL_NODEPTR;
  if (self != JC_NOVAR) {
    struct jc_vars outer = { 0, self };
    struct jc_fvs fv = { 0, 0, 0, &outer };
    for (int i = 0; i < ndefs; i++)
      if (defs[i].var != self)
        jc_fv(&fv, 0, defs[i].exp);
    if (fv.n > 0) {
      self_stub = jc_mkstub(root_arity);
      env = jc_bind_ref(env, self, self_stub);
    }
  }
  NODEPTR *stubs = jc_alloc((size_t)(ndefs + 1) * sizeof(NODEPTR));
  for (int i = 0; i < ndefs; i++) {
    stubs[i] = NIL_NODEPTR;
    if (defs[i].var == self)
      continue;
    /* Only need a forward stub if an earlier def references defs[i].var
     * (later defs and the root see fun directly, and lifted helpers inside
     * defs[i] get a local_stub on demand in jc_lifted_fun). */
    bool need_stub = false;
    for (int j = 0; j < i && !need_stub; j++)
      if (defs[j].var != self && jc_has_fv(defs[j].exp, defs[i].var))
        need_stub = true;
    if (need_stub)
      stubs[i] = jc_mkstub(jc_peel_lams(defs[i].exp, &body));
  }
  for (int i = ndefs; i-- > 0; )
    if (!is_NIL(stubs[i]))
      env = jc_bind_ref(env, defs[i].var, stubs[i]);
  for (int i = 0; i < ndefs; i++) {
    if (defs[i].var == self)
      continue;
    int id = 0;
    NODEPTR fun = jc_lifted_fun(env, &id, defs[i].var, defs[i].orig, defs[i].exp, defs[i].var);
    if (!is_NIL(stubs[i]))
      JIT(stubs[i])->jd_refs[0] = JIT(stubs[i])->jd_orig = fun;
    env = jc_bind_ref(env, defs[i].var, fun);
  }
  int id = 0;
  NODEPTR res = jc_lifted_fun(env, &id, self, jx[0].orig, e, self);
  if (!is_NIL(self_stub))
    JIT(self_stub)->jd_refs[0] = JIT(self_stub)->jd_orig = res;
  return res;
}

/* Cost of a decompiled extraction, lower is simpler (see Mhs.Extract.codeCost):
 *  - cycles: references to nodes that start cycles of their own;
 *  - extra: definitions other than self + lambdas other than the root's parameters;
 *  - params: number of parameters of the root;
 *  - size: AST node count across all definitions and the body. */
struct jc_cost {
  int cycles;
  int extra;
  int params;
  int size;
};

static bool
jc_cost_less(struct jc_cost a, struct jc_cost b)
{
  if (a.cycles != b.cycles) return a.cycles < b.cycles;
  if (a.extra != b.extra)   return a.extra < b.extra;
  if (a.params != b.params) return a.params < b.params;
  return a.size < b.size;
}

static int
jc_lams_in(struct jc_exp *e)
{
  if (!e)
    return 0;
  switch (e->kind) {
  case JE_LAM:    return 1 + jc_lams_in(e->a);
  case JE_APP:    return jc_lams_in(e->a) + jc_lams_in(e->b);
  case JE_LET1:
  case JE_LETREC: return jc_lams_in(e->a) + jc_lams_in(e->b);
  case JE_CASE: {
    int n = jc_lams_in(e->a) + jc_lams_in(e->b);
    for (int i = 0; i < e->narms; i++)
      n += jc_lams_in(e->arms[i].rhs);
    return n;
  }
  default:        return 0;
  }
}

static int
jc_exp_size(struct jc_exp *e)
{
  if (!e)
    return 0;
  switch (e->kind) {
  case JE_LAM:    return 1 + jc_exp_size(e->a);
  case JE_APP:    return 1 + jc_exp_size(e->a) + jc_exp_size(e->b);
  case JE_LET1:
  case JE_LETREC: return 1 + jc_exp_size(e->a) + jc_exp_size(e->b);
  case JE_CASE: {
    int n = 1 + jc_exp_size(e->a) + jc_exp_size(e->b);
    for (int i = 0; i < e->narms; i++)
      n += jc_exp_size(e->arms[i].rhs);
    return n;
  }
  default:        return 1;
  }
}

/* Compute the codeCost of the current jx[0..jx_n-1] extraction. */
static struct jc_cost
jc_code_cost(void)
{
  int ndefs;
  struct jc_exp *e, *root_exp, *root_body;
  struct jc_env *env;
  struct jc_def *defs = jc_prog(&ndefs, &e, &env);

  jc_nfresh = 1;
  for (int i = 0; i < ndefs; i++)
    defs[i].exp = jc_dec(defs[i].exp);
  e = jc_dec(e);

  int self = JC_NOVAR;
  root_exp = e;
  if (e->kind == JE_VAR) {
    for (int i = 0; i < ndefs; i++) {
      if (defs[i].var == e->var) {
        self = e->var;
        root_exp = defs[i].exp;
        break;
      }
    }
  } else if (e->kind == JE_LETREC) {
    self = e->var;
    root_exp = e->a;
  }

  int params = jc_peel_lams(root_exp, &root_body);
  int others = 0;
  int inner = jc_lams_in(root_body);
  int size = jc_exp_size(e);
  for (int i = 0; i < ndefs; i++) {
    size += jc_exp_size(defs[i].exp);
    if (defs[i].var != self) {
      others++;
      inner += jc_lams_in(defs[i].exp);
    }
  }
  int cycles = 0;
  for (int i = 0; i < jx_n; i++)
    if (jx[i].kind == JX_CYCLE)
      cycles++;

  return (struct jc_cost){ cycles, others + inner, params, size };
}

/* Collect candidate roots from the current jx[0..jx_n-1] extraction:
 * copied nodes (other than 0) that can reach the root 0 (i.e., nodes on a
 * cycle through the root), plus nodes that started cycles of their own.
 * Returns a malloc'd array of NODEPTRs (caller frees), or NULL on OOM/none. */
static NODEPTR *
jc_root_candidates(int *out_n)
{
  *out_n = 0;
  if (jx_n <= 1)
    return NULL;
  /* Fast check with zero allocations: most hot nodes are non-cyclic and have
   * neither a reference back to root 0 nor any JX_CYCLE entry. */
  bool has_self = false, has_cycle = false;
  for (int i = 0; i < jx_n; i++) {
    if (jx[i].kind == JX_COPY) {
      if (jx[i].fun.index == 0 || jx[i].arg.index == 0)
        has_self = true;
    } else if (jx[i].kind == JX_CYCLE) {
      has_cycle = true;
    }
  }
  if (!has_self && !has_cycle)
    return NULL;

#define JC_MAX_ROOT_CANDS 32
  NODEPTR *cands = MALLOC(JC_MAX_ROOT_CANDS * sizeof(NODEPTR));
  if (!cands)
    return NULL;
  int nc = 0;

  if (has_self) {
    /* Build reverse adjacency list for JX_COPY edges into jx[0..jx_n-1]. */
    int *head = MALLOC((size_t)jx_n * sizeof(int));
    int *edge_to = MALLOC((size_t)(2 * jx_n) * sizeof(int));
    int *edge_next = MALLOC((size_t)(2 * jx_n) * sizeof(int));
    bool *seen = CALLOC((size_t)jx_n, sizeof(bool));
    int *queue = MALLOC((size_t)jx_n * sizeof(int));
    if (!head || !edge_to || !edge_next || !seen || !queue) {
      FREE_SZ(head, (size_t)jx_n * sizeof(int));
      FREE_SZ(edge_to, (size_t)(2 * jx_n) * sizeof(int));
      FREE_SZ(edge_next, (size_t)(2 * jx_n) * sizeof(int));
      FREE_SZ(seen, (size_t)jx_n * sizeof(bool));
      FREE_SZ(queue, (size_t)jx_n * sizeof(int));
      FREE_SZ(cands, JC_MAX_ROOT_CANDS * sizeof(NODEPTR));
      return NULL;
    }
    for (int i = 0; i < jx_n; i++)
      head[i] = -1;
    int ne = 0;
    for (int i = 0; i < jx_n; i++) {
      if (jx[i].kind != JX_COPY)
        continue;
      int js[2] = { jx[i].fun.index, jx[i].arg.index };
      for (int k = 0; k < 2; k++) {
        int j = js[k];
        if (j >= 0) {
          edge_to[ne] = i;
          edge_next[ne] = head[j];
          head[j] = ne++;
        }
      }
    }
    /* Reverse BFS from root 0: every visited node can reach 0, so it is on a
     * cycle through 0. */
    int qh = 0, qt = 0;
    queue[qt++] = 0;
    seen[0] = true;
    while (qh < qt) {
      int j = queue[qh++];
      for (int e = head[j]; e >= 0; e = edge_next[e]) {
        int i = edge_to[e];
        if (!seen[i]) {
          seen[i] = true;
          queue[qt++] = i;
        }
      }
    }
    /* Only consider nodes on cycles through the root (seen[i]) and nodes that
     * start cycles of their own.  If there are too many candidates (e.g., a
     * large mutually recursive function with hundreds of cycle nodes), skip
     * the search rather than spending quadratic compile time re-extracting all
     * of them. */
    for (int i = 1; i < jx_n; i++) {
      if (!((seen[i] && jx[i].kind == JX_COPY) || jx[i].kind == JX_CYCLE))
        continue;
      NODEPTR r = jx_skip_ind(jx[i].ref);
      if (is_VIRT(r) || !is_AP(FUN(r)))
        continue;
      if (nc >= JC_MAX_ROOT_CANDS) {
        nc = 0;
        break;
      }
      cands[nc++] = r;
    }
    FREE_SZ(head, (size_t)jx_n * sizeof(int));
    FREE_SZ(edge_to, (size_t)(2 * jx_n) * sizeof(int));
    FREE_SZ(edge_next, (size_t)(2 * jx_n) * sizeof(int));
    FREE_SZ(seen, (size_t)jx_n * sizeof(bool));
    FREE_SZ(queue, (size_t)jx_n * sizeof(int));
  } else {
    for (int i = 1; i < jx_n; i++) {
      if (jx[i].kind != JX_CYCLE)
        continue;
      NODEPTR r = jx_skip_ind(jx[i].ref);
      if (is_VIRT(r) || !is_AP(FUN(r)))
        continue;
      if (nc >= JC_MAX_ROOT_CANDS) {
        nc = 0;
        break;
      }
      cands[nc++] = r;
    }
  }
  if (nc == 0) {
    FREE_SZ(cands, JC_MAX_ROOT_CANDS * sizeof(NODEPTR));
    return NULL;
  }
  *out_n = nc;
  return cands;
}

/* Does the current extraction copy node q (i.e., q is in extractionCode)? */
static bool
jc_extraction_has(NODEPTR q)
{
  for (int i = 0; i < jx_n; i++)
    if (jx[i].kind == JX_COPY && jx[i].orig.node_bits == q.node_bits)
      return true;
  return false;
}

/* Given an already-extracted hot node best (with jx[0..jx_n-1] holding its
 * extraction), find the simplest root node of the recursive function it
 * belongs to (port of Mhs.Extract.extractFunction).  Every node on the cycle
 * of a recursive function is a rotation of it, and any of them can get hot;
 * the function as written has the lowest jc_code_cost.  Tries the other nodes
 * on cycles through the root and nodes that start cycles of their own, taking
 * the lowest-cost root whose extraction still includes the current node, until
 * no simpler root is found.  On return, jx[0..jx_n-1] holds the extraction of
 * the returned node (unless re-extraction fails, in which case *ok is false). */
static NODEPTR
jc_find_best_root(struct engine *eng, NODEPTR best, bool *ok)
{
  *ok = true;
  int nc = 0;
  NODEPTR *cands = jc_root_candidates(&nc);
  if (!cands)
    return best;

  /* Save the initial extraction so that if no simpler root is found we restore
   * it without re-running jx_extract. */
#define JC_ROOT_PROBE_MAX 512
  NODEPTR orig = best;
  int saved_n = jx_n;
  int saved_copies = jx_copies;
  struct jx_entry *saved = MALLOC((size_t)saved_n * sizeof(struct jx_entry));
  if (saved)
    memcpy(saved, jx, (size_t)saved_n * sizeof(struct jx_entry));

  struct jc_cost best_cost;
  bool have_cost = false;
  if (MHS_SETJMP(jc_failed) == 0) {
    best_cost = jc_code_cost();
    have_cost = true;
  }
  jc_free_all();

  /* Use a bounded extraction limit while probing candidates: a true cycle
   * rotation has roughly the same number of copied nodes near the root,
   * whereas using JC_LIMIT (4000, explore 16000) lets mutually-recursive
   * callees burn millions of instructions per candidate.  Once the best root
   * is chosen, we re-extract it at full JC_LIMIT. */
  int cur_copies = saved_copies;
  NODEPTR last_extracted = best;
  int last_limit = JC_LIMIT;
  while (have_cost && cands) {
    int slim = cur_copies * 2;
    if (slim < 128) slim = 128;
    if (slim > JC_ROOT_PROBE_MAX) slim = JC_ROOT_PROBE_MAX;
    NODEPTR next_root = NIL_NODEPTR;
    struct jc_cost next_cost = best_cost;
    int next_copies = cur_copies;
    for (int i = 0; i < nc; i++) {
      NODEPTR c = jx_skip_ind(cands[i]);
      if (is_VIRT(c) || !is_AP(FUN(c)) || LABEL(c) < eng->heap_start)
        continue;
      last_extracted = NIL_NODEPTR;
      if (!jx_extract(eng, c, slim, false))
        continue;
      last_extracted = c;
      last_limit = slim;
      if (!jc_extraction_has(best))
        continue;
      struct jc_cost cost;
      bool cok = false;
      if (MHS_SETJMP(jc_failed) == 0) {
        cost = jc_code_cost();
        cok = true;
      }
      jc_free_all();
      if (cok && jc_cost_less(cost, next_cost)) {
        next_cost = cost;
        next_root = c;
        next_copies = jx_copies;
      }
    }
    FREE_SZ(cands, JC_MAX_ROOT_CANDS * sizeof(NODEPTR));
    cands = NULL;
    if (is_NIL(next_root))
      break;
    best = next_root;
    best_cost = next_cost;
    cur_copies = next_copies;
    if (last_extracted.node_bits != best.node_bits) {
      if (!jx_extract(eng, best, slim, false)) {
        FREE_SZ(saved, (size_t)saved_n * sizeof(struct jx_entry));
        *ok = false;
        return best;
      }
      last_extracted = best;
      last_limit = slim;
    }
    cands = jc_root_candidates(&nc);
  }
  FREE_SZ(cands, JC_MAX_ROOT_CANDS * sizeof(NODEPTR));
  if (best.node_bits == orig.node_bits && saved) {
    memcpy(jx, saved, (size_t)saved_n * sizeof(struct jx_entry));
    jx_n = saved_n;
    jx_copies = saved_copies;
  } else if (last_extracted.node_bits != best.node_bits || last_limit < JC_LIMIT) {
    if (!jx_extract(eng, best, JC_LIMIT, false))
      *ok = false;
  }
  FREE_SZ(saved, (size_t)saved_n * sizeof(struct jx_entry));
  return best;
}

/* Rewrite under-applied combinator PAPs in the extracted graph in place:
 *   C (C x)        -> x            (0 cells, non-root)
 *   C' (C x)       -> C'B x        (0 cells)
 *   B' x y         -> B (x y)      (1 cell)
 *   Z x y          -> K (x y)      (1 cell)
 *   C'B x y z      -> B (x z) y    (2 cells)
 *   C' (C'B x) y z -> B (B (x z)) y (3 cells)
 * so that x y / x z become shared heap nodes (and JX_REDEX when saturated)
 * rather than being inlined inside a lambda body.  Skips permanent nodes and
 * nodes currently on the evaluation stack. */
static bool
jc_rewrite_pap(struct engine *eng)
{
  bool changed = false;
  for (int i = 0; i < jx_n; i++) {
    if (jx[i].kind != JX_COPY)
      continue;
    NODEPTR n = jx[i].orig;
    if (is_VIRT(n) || LABEL(n) < eng->heap_start)
      continue;
    if (get_XTAG(n) != X_AP)
      continue;
    NODEPTR fun = jx_skip_ind(FUN(n));
    enum node_tag funt = get_XTAG(fun);
    NODEPTR arg = jx_skip_ind(ARG(n));
    NODEPTR arg_orig = gc_skip_jit(arg);
    enum node_tag arg_origt = get_XTAG(arg_orig);
    NODEPTR funfun = NIL_NODEPTR;
    NODEPTR ffa = NIL_NODEPTR;
    int kind = 0;               /* 1=B'xy, 2=Zxy, 3=C'Bxyz, 4=C(Cx), 5=C'(Cx), 6=C'(C'Bx)yz */
    if (funt == T_C && i > 0 && arg_origt == X_AP && get_XTAG(jx_skip_ind(FUN(arg_orig))) == T_C) {
      kind = 4;
    } else if (funt == T_CC && arg_origt == X_AP && get_XTAG(jx_skip_ind(FUN(arg_orig))) == T_C) {
      kind = 5;
    } else if (funt == X_AP) {
      funfun = jx_skip_ind(FUN(fun));
      enum node_tag funfunt = get_XTAG(funfun);
      if (funfunt == T_BB) {
        if (get_XTAG(jx_skip_ind(ARG(fun))) == T_I)
          continue;
        kind = 1;
      } else if (funfunt == T_Z) {
        enum node_tag xt = get_XTAG(jx_skip_ind(ARG(fun)));
        if (xt == T_I || xt == T_K)
          continue;
        kind = 2;
      } else if (funfunt == X_AP) {
        enum node_tag fff = get_XTAG(jx_skip_ind(FUN(funfun)));
        if (fff == T_CCB) {
          if (get_XTAG(jx_skip_ind(ARG(fun))) == T_I)
            continue;
          kind = 3;
        } else if (fff == T_CC) {
          ffa = gc_skip_jit(jx_skip_ind(ARG(funfun)));
          if (get_XTAG(ffa) == X_AP && get_XTAG(jx_skip_ind(FUN(ffa))) == T_CCB)
            kind = 6;
        }
      }
    }
    if (!kind)
      continue;
    bool on_stk = false;
    for (NODEPTR *sp = eng->stack_ptr; sp < eng->stack_bot; sp++) {
      if (jx_skip_ind(*sp).node_bits == n.node_bits) {
        on_stk = true;
        break;
      }
    }
    if (on_stk)
      continue;
    int need = kind == 6 ? 3 : kind == 3 ? 2 : (kind == 1 || kind == 2) ? 1 : 0;
    if (jc_nodes + need > JC_MAX_NODES / 2)
      break;
    if (kind == 1) {
      NODEPTR x = jx_skip_ind(ARG(fun));
      NODEPTR y = arg;
      NODEPTR xy = new_ap(eng, x, y);
      jc_nodes += 1;
      FUN(n) = combB;
      ARG(n) = xy;
    } else if (kind == 2) {
      NODEPTR x = jx_skip_ind(ARG(fun));
      NODEPTR y = arg;
      NODEPTR xy = new_ap(eng, x, y);
      jc_nodes += 1;
      FUN(n) = combK;
      ARG(n) = xy;
    } else if (kind == 3) {
      NODEPTR x = jx_skip_ind(ARG(funfun));
      NODEPTR y = jx_skip_ind(ARG(fun));
      NODEPTR z = arg;
      NODEPTR xz = new_ap(eng, x, z);
      NODEPTR bxz = new_ap(eng, combB, xz);
      jc_nodes += 2;
      FUN(n) = bxz;
      ARG(n) = y;
    } else if (kind == 4) {
      NODEPTR x = jx_skip_ind(ARG(arg_orig));
      if (x.node_bits == n.node_bits)
        continue;
      set_IND(n, x);
    } else if (kind == 5) {
      NODEPTR x = jx_skip_ind(ARG(arg_orig));
      FUN(n) = combCCB;
      ARG(n) = x;
    } else {
      NODEPTR x = jx_skip_ind(ARG(ffa));
      NODEPTR y = jx_skip_ind(ARG(fun));
      NODEPTR z = arg;
      NODEPTR xz = new_ap(eng, x, z);
      NODEPTR bxz = new_ap(eng, combB, xz);
      NODEPTR bbxz = new_ap(eng, combB, bxz);
      jc_nodes += 3;
      FUN(n) = bbxz;
      ARG(n) = y;
    }
    COUNT(eng->num_jit_pap);
    changed = true;
  }
  return changed;
}

/* Compile the function f, which must be evaluated, to machine code.
 * Returns the compiled function, or f if it is not a function, i.e., a
 * partial application, or cannot be compiled.
 * When find_root is true (+RTS -j), searches for the simplest root on a
 * recursive cycle, reports the chosen root in *out_root, checks whether it
 * is on the eval stack (*out_on_stack), and defers (*out_waited) if a
 * reschedule would disturb a callback or another compiled function.
 * There must be JC_MAX_NODES free nodes. */
static NODEPTR
jit_compile_ex(struct engine *eng, NODEPTR f, bool no_ticks, int min_work,
               bool find_root, int debug, NODEPTR *out_root, bool *out_on_stack,
               bool *out_waited, const char **out_why, counter_t *kind_counts)
{
  NODEPTR res = NIL_NODEPTR;
  NODEPTR target = jx_skip_ind(f);
  bool on_stack = false;
  bool waited = false;
  bool extracted;
#if WANT_ENGINES
  mtx_lock(&jit_mtx);
#endif
#if WANT_STDIO
  if (jit_show) {
    fputs("*JIT*", stderr);
    fflush(stderr);
  }
#endif
  jc_eng = eng;
  jc_why = 0;
  jc_no_ticks = no_ticks;
  jc_min_work = min_work;
  jc_debug = debug | jit_debug;
  eng->jit_micros -= GETTIMEMICRO();
  extracted = jx_extract(eng, target, JC_LIMIT, !find_root);
  if (extracted && find_root) {
    target = jc_find_best_root(eng, target, &extracted);
    jc_why = 0;
    if (extracted) {
      if (is_VIRT(target) || !is_AP(FUN(target))) {
        jc_why = "not a function";
        extracted = false;
      } else if (LABEL(target) < eng->heap_start) {
        jc_why = "a permanent node of the runtime";
        extracted = false;
      } else {
        for (NODEPTR *p = eng->stack_ptr; p < eng->stack_bot && !on_stack; p++)
          on_stack = p->node_bits == target.node_bits;
        if (on_stack) {
          /* Cannot reschedule across an unsafe C callback frame. */
          if (eng->in_direct_callback) {
            waited = true;
            extracted = false;
          } else {
            /* It needs a reschedule, which loses the work of the compiled
             * functions that are on the stack (each has its node there). */
            for (NODEPTR *p = eng->stack_ptr; p < eng->stack_bot; p++) {
              if (!is_VIRT(*p) && FUN(*p).node_bits == MK_DATA_TAG(D_JIT)) {
                waited = true;
                extracted = false;
                break;
              }
            }
          }
        }
      }
    }
  }
  if (extracted) {
    jc_nodes = 0;
    for (int pass = 0; pass < 4 && jc_rewrite_pap(eng); pass++) {
      extracted = jx_extract(eng, target, JC_LIMIT, !find_root);
      if (!extracted)
        break;
    }
    if (extracted) {
      if (MHS_SETJMP(jc_failed) == 0) {
        res = jc_compile();
        if (!is_NIL(res) && kind_counts) {
          for (int i = 0; i < jx_n; i++)
            kind_counts[jx[i].kind]++;
        }
      } else {
        if (jc_debug)
          fprintf(stderr, "JIT: cannot compile: %s\n", jc_why);
        res = NIL_NODEPTR;
      }
      jc_free_all();
    }
  }
  if (out_root)
    *out_root = target;
  if (out_on_stack)
    *out_on_stack = on_stack;
  if (out_waited)
    *out_waited = waited;
  if (out_why)
    *out_why = jc_why;
  jc_no_ticks = false;
  jc_min_work = 0;
  jc_debug = 0;
  jc_eng = NULL;
#if WANT_STDIO
  if (jit_show) {
    fputs("\b\b\b\b\b     \b\b\b\b\b", stderr);
    fflush(stderr);
  }
#endif
#if WANT_ENGINES
  mtx_unlock(&jit_mtx);
#endif
#if !defined(__APPLE__)
  /* Flip newly written pages back to RX after releasing jit_mtx (ERR-safe). */
  if (extracted)
    jit_code_finish_write(eng);
#endif
  eng->jit_micros += GETTIMEMICRO();
  return is_NIL(res) ? f : res;
}

NODEPTR
jit_compile(struct engine *eng, NODEPTR f, int debug)
{
  return jit_compile_ex(eng, f, false, 0, false, debug, NULL, NULL, NULL, NULL, NULL);
}

#undef I_LABEL
#undef I_B
#undef I_BCOND
#undef I_MOV
#undef I_OP3
#undef I_OP2
#undef I_ADDI
#undef I_CMP
#undef I_CMPI
#undef I_LOAD
#undef I_STORE
#undef I_PUSH
#undef I_CPUSH
#undef I_CPOP
#undef WORD
#undef CELL
#undef ARG_OFF
