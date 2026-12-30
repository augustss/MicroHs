/* Copyright 2026 Lennart Augustsson
 * See LICENSE file for full license.
 */
/*
 * Extracting the code of a function from the graph: the part of the graph of
 * its value that is code, i.e., the partial applications that make up the
 * function.  It is the input of the JIT.
 * This file is included by eval.c.  lib/Mhs/Extract.hs is the same algorithm
 * in Haskell, except that it does not look through compiled code (see below).
 *
 * The graph is traversed depth first from the root, and the application
 * nodes that are code, i.e., partial applications, are copied into an array.
 * The traversal stops at
 *  - data: a value, or a constructor with its fields;
 *  - a redex, i.e., an application with as many arguments as its head needs;
 *    it can be shared, so the copy refers to it instead;
 *  - a node that starts a cycle, other than the root (unless keep_cycles is
 *    set and the node was not entered through already-compiled D_JIT code, in
 *    which case the cycle is kept as a definition for the JIT to compile).
 *    That a node starts a cycle is only known when the traversal comes back
 *    to it, so it is copied first; when dropped, its copy and everything
 *    after it in the array is dropped, and it becomes a reference;
 *  - a node beyond the exploration limit: JX_EXPLORE times the size limit
 *    copies made, counting the ones that are dropped, so a graph with many
 *    cycles cannot make it explore the same nodes over and over.  It also
 *    bounds the depth of the recursion.
 * The array, with a hash table on the address (jx_lookup), is also the table
 * of visited nodes, so sharing is kept.  A cycle back to the root is a
 * reference to the root's copy, entry 0.
 *
 * Compiled code is looked through: where the traversal finds a D_JIT node,
 * it goes on in the graph that the code was compiled from, jd_orig.  So a
 * function has the functions that it uses in it, also the ones that were
 * compiled before it.  That matters with +RTS -j, where a partial application
 * inside a function often gets hot, and is compiled, before the function
 * does: if its code were a value, the function would be a few pieces that
 * call each other through the evaluator.  When such a node is not copied
 * after all, since it starts a cycle or is cut, the reference is to the
 * compiled code, and not to the graph it was compiled from.
 * That goes for a function that the lambda lifting made too: its original is
 * the graph that jit.c makes for it.  Code without parameters (arity 0) is
 * not a value but a redex, and is not looked through (e.g., an arity-0 thunk
 * stub).  The root is not looked through: a partial application of compiled
 * code is not a function to extract.
 *
 * Finding the cycles needs a depth first traversal, but cutting the copy at
 * the size limit in depth first order would spend it on whatever is first,
 * e.g., the rotations of a balance function, and cut the tests near the root.
 * So the traversal explores more, and then jx_select keeps the copied nodes
 * that are nearest the root, breadth first, up to the size limit.
 *
 * The graph must not change while it is extracted, or while the result is
 * used: nothing may evaluate the redexes in it, and there must be no garbage
 * collection, which removes indirections and frees nodes.
 */
#define JX_EXPLORE 4            /* explore up to this many times the size limit */

/* What an entry is: a copied application, i.e., code, or why the copy
 * stopped at a node, and refers to it instead: a value or a constructor
 * with its fields (data), a redex, the start of a cycle, or the size limit
 * (cut, since the nodes furthest from the root are cut). */
enum jx_kind { JX_COPY, JX_DATA, JX_REDEX, JX_CYCLE, JX_CUT };

/* An operand of a copied application: an entry, or a leaf. */
struct jx_opnd {
  int     index;                /* the entry, or -1 for a leaf */
  NODEPTR leaf;                 /* a combinator, primitive, constructor, FFI function, or tick,
                                 * which never changes */
};

struct jx_entry {
  NODEPTR        orig;          /* the node it is a copy of, or refers to */
  NODEPTR        ref;           /* the node as it was found: orig, or the compiled code
                                 * that orig is the original of; only used by jx_extract */
  enum jx_kind   kind;
  bool           active;        /* being copied, i.e., on the traversal stack */
  bool           starts_cycle;  /* the traversal came back to it while it was active */
  struct jx_opnd fun, arg;      /* for JX_COPY */
};

static struct jx_entry *jx;     /* the extracted subgraph; jx[0] is the root */
static int jx_n;                /* the number of entries */
static int jx_copies;           /* the number of JX_COPY entries */
static int jx_limit;            /* the size limit: the most JX_COPY entries in the result */
static int jx_made;             /* the number of copies made, also dropped ones */
static int jx_max_limit;        /* the limit that jx and jx_table are allocated for */
static bool jx_through;         /* in the traversal: look through compiled code */
static bool jx_keep_cycles;     /* keep uncompiled non-root cycles as definitions */

/* Skip indirections. */
static NODEPTR
jx_skip_ind(NODEPTR p)
{
  while (!is_VIRT(p) && FUN(p).node_bits == MK_DATA_TAG(D_IND))
    p = ARG(p);
  return p;
}

/* What the node p is: a partial application, i.e., code to copy, data, or a
 * redex.  The arguments on the spine are counted, and compared with the
 * arity of the head. */
static enum jx_kind
jx_classify(struct engine *eng, NODEPTR p)
{
  int d = 0;                    /* arguments so far */
  bool pap = false;             /* a partial application of compiled code */
  NODEPTR n = p;
  for (;;) {
    if (is_VIRT(n)) {
      int a = arity_virt(eng, n);
      return a < 0 ? JX_DATA : d < a ? JX_COPY : pap ? JX_DATA : JX_REDEX;
    }
    NODEPTR f = FUN(n);
    if (is_AP(f)) {
      d++;
      n = f;
      continue;
    }
    if (f.node_bits > MK_DATA_TAG(D_JIT))
      return JX_DATA;
    switch (get_DATA_TAG(f)) {
    case D_IND:      n = ARG(n); continue;
    case D_IO_CCALL: return d < FFI_IX(GETVALUE(n)).ffi_arity ? JX_COPY : JX_REDEX;
    case D_TICK:     return d < 1 ? JX_COPY : JX_REDEX;
    case D_JIT:
      if (d >= (int)JIT(n)->jd_arity)
        return pap ? JX_DATA : JX_REDEX;
      /* Compiled code, or a partial application of it: a value.  Looked
       * through, it is what it was compiled from, which is code to copy if
       * that is a partial application too.  It need not be: the code has a
       * parameter for every lambda of the function, and the head of the
       * original can be a combinator that needs fewer arguments.  Then it
       * stays a value.  Not looked through, there is nothing to copy. */
      if (jx_through && !is_NIL(JIT(n)->jd_orig)) {
        pap = true;
        n = JIT(n)->jd_orig;
        continue;
      }
      return JX_DATA;
    case D_BADDYN:   return JX_REDEX; /* evaluating it is an error */
    default:         return d == 0 ? JX_DATA : JX_REDEX; /* a value, or an error */
    }
  }
}

/* Would evaluating p do a reduction? */
bool
jx_is_redex(struct engine *eng, NODEPTR p)
{
  return jx_classify(eng, p) == JX_REDEX;
}

/* A hash table from the address of a node to its entry.  The slots carry
 * the generation of the extraction, so the table never needs clearing.
 * Dropping entries (see jx_visit) leaves slots behind; a slot only counts if
 * its entry is still in use for the same node, since indices are reused. */
struct jx_slot { uint32_t gen; int index; };
static struct jx_slot *jx_table;
static uint32_t jx_table_bits, jx_gen;
static uint32_t jx_nslots;      /* slots used in this generation */

static INLINE uint32_t
jx_hash(NODEPTR p)
{
  return (uint32_t)(((uint64_t)p.node_bits >> 4) * 0x9E3779B97F4A7C15ULL >> (64 - jx_table_bits));
}

static int
jx_lookup(NODEPTR p)
{
  uint32_t mask = (1u << jx_table_bits) - 1;
  for (uint32_t h = jx_hash(p); jx_table[h].gen == jx_gen; h = (h + 1) & mask) {
    int i = jx_table[h].index;
    if (i < jx_n && jx[i].orig.node_bits == p.node_bits)
      return i;
  }
  return -1;
}

static void
jx_insert1(NODEPTR p, int i)
{
  uint32_t mask = (1u << jx_table_bits) - 1;
  uint32_t h = jx_hash(p);
  while (jx_table[h].gen == jx_gen)
    h = (h + 1) & mask;
  jx_table[h] = (struct jx_slot){ jx_gen, i };
  jx_nslots++;
}

static void
jx_insert(NODEPTR p, int i)
{
  if (2 * (jx_nslots + 1) > (1u << jx_table_bits)) {
    /* Too many slots of dropped entries; a new generation with the live ones. */
    jx_gen++;
    jx_nslots = 0;
    for (int j = 0; j < jx_n; j++)
      if (j != i)
        jx_insert1(jx[j].orig, j);
  }
  jx_insert1(p, i);
}

/* Visit a node, and copy it if it is code. */
static struct jx_opnd
jx_visit(struct engine *eng, NODEPTR p)
{
  struct jx_opnd o = { -1, NIL_NODEPTR };
  p = jx_skip_ind(p);
  if (is_VIRT(p)) {
    o.leaf = p;
    return o;
  }
  /* Look through compiled code, at what it was compiled from.  The original
   * of explicitly compiled code is the node itself, which can have been
   * compiled again by +RTS -j, and then it is an indirection to that code.
   *
   * Note: we currently look through every D_JIT node unconditionally (and fall
   * back to referencing the D_JIT node if its graph starts a cycle or hits the
   * size cut).  An option to try is stopping at large D_JIT nodes and only
   * looking through (inlining) a D_JIT node when its original graph is small,
   * to avoid duplicating large already-compiled functions into callers. */
  NODEPTR ref = p;
  while (jx_through && !is_VIRT(p) && FUN(p).node_bits == MK_DATA_TAG(D_JIT) &&
         JIT(p)->jd_arity > 0 && !is_NIL(JIT(p)->jd_orig))
    p = jx_skip_ind(JIT(p)->jd_orig);
  if (is_VIRT(p)) {
    o.leaf = p;
    return o;
  }
  int found = jx_lookup(p);
  if (found >= 0) {
    if (jx[found].active && found != 0)
      jx[found].starts_cycle = true;
    o.index = found;
    return o;
  }
  enum jx_kind k;
  NODEPTR f = FUN(p);
  if (is_AP(f)) {
    k = jx_classify(eng, p);
  } else if (f.node_bits > MK_DATA_TAG(D_JIT)) {
    k = JX_DATA;
  } else {
    switch (get_DATA_TAG(f)) {
    case D_IO_CCALL:
    case D_TICK:
      o.leaf = p;               /* a function, which never changes */
      return o;
    case D_BADDYN:
    case D_JIT:
      k = jx_classify(eng, p);
      break;
    default:
      k = JX_DATA;
      break;
    }
  }
  if (k == JX_COPY && jx_made >= JX_EXPLORE * jx_limit)
    k = JX_CUT;
  int i = jx_n++;
  jx[i] = (struct jx_entry){ .orig = p, .ref = ref, .kind = k };
  jx_insert(p, i);
  o.index = i;
  if (k != JX_COPY)
    return o;
  jx_copies++;
  jx_made++;
  jx[i].active = true;
  /* Nothing changes the graph during the traversal, so the fields can be
   * read whenever (Mhs.Extract reads each one just before it visits it). */
  struct jx_opnd fo = jx_visit(eng, FUN(p));
  struct jx_opnd ao = jx_visit(eng, ARG(p));
  jx[i].fun = fo;
  jx[i].arg = ao;
  jx[i].active = false;
  if (jx[i].starts_cycle && (!jx_keep_cycles || ref.node_bits != p.node_bits)) {
    /* Drop the copy, and everything after it.  When jx_keep_cycles is set,
     * only drop cycles that were entered through already-compiled D_JIT code
     * (ref != p), keeping uncompiled cycles so the JIT compiles them too. */
    for (int j = i; j < jx_n; j++)
      if (jx[j].kind == JX_COPY)
        jx_copies--;
    jx_n = i + 1;
    jx[i] = (struct jx_entry){ .orig = p, .ref = ref, .kind = JX_CYCLE };
  }
  return o;
}

/* Keep the jx_limit copied nodes that are nearest the root, breadth first.
 * A copied node that is used by a kept one, but is not kept itself, becomes
 * a cut reference, and what is only reachable through it is dropped.  The
 * kept entries stay in the same order, so the root stays entry 0.
 * Returns false on allocation failure (never calls ERR). */
static bool
jx_select(void)
{
  size_t nsz = jx_n ? (size_t)jx_n : 1;
  int *queue = MALLOC(nsz * sizeof(int));
  int *newi = MALLOC(nsz * sizeof(int));   /* new index, -1 if dropped */
  bool *keep = CALLOC(nsz, sizeof(bool));  /* a copied node that is kept */
  if (!queue || !newi || !keep) {
    FREE_SZ(queue, nsz * sizeof(int));
    FREE_SZ(newi, nsz * sizeof(int));
    FREE_SZ(keep, nsz * sizeof(bool));
    return false;
  }
  for (int i = 0; i < jx_n; i++)
    newi[i] = -1;
  int qh = 0, qt = 0, kept = 1;
  queue[qt++] = 0;
  keep[0] = true;
  newi[0] = 0;                  /* used */
  while (qh < qt) {
    int i = queue[qh++];
    struct jx_opnd os[2] = { jx[i].fun, jx[i].arg };
    for (int k = 0; k < 2; k++) {
      int j = os[k].index;
      if (j < 0 || newi[j] >= 0)
        continue;
      newi[j] = 0;              /* used */
      if (jx[j].kind == JX_COPY && kept < jx_limit) {
        keep[j] = true;
        kept++;
        queue[qt++] = j;
      }
    }
  }
  /* Compact: the new index is never larger than the old one. */
  int n = 0;
  for (int i = 0; i < jx_n; i++)
    if (newi[i] >= 0)
      newi[i] = n++;
  for (int i = 0; i < jx_n; i++) {
    if (newi[i] < 0)
      continue;
    struct jx_entry e = jx[i];
    if (e.kind == JX_COPY) {
      if (keep[i]) {
        if (e.fun.index >= 0) e.fun.index = newi[e.fun.index];
        if (e.arg.index >= 0) e.arg.index = newi[e.arg.index];
      } else {
        e.kind = JX_CUT;
      }
    }
    jx[newi[i]] = e;
  }
  jx_n = n;
  jx_copies = kept;
  FREE_SZ(queue, nsz * sizeof(int));
  FREE_SZ(newi, nsz * sizeof(int));
  FREE_SZ(keep, nsz * sizeof(bool));
  return true;
}

/* Extract the code of the function r, with at most limit copied nodes, into
 * jx[0..jx_n-1].  Return false if r is not a function, i.e., a partial
 * application (or on out-of-memory); r should be evaluated first. */
bool
jx_extract(struct engine *eng, NODEPTR r, int limit, bool keep_cycles)
{
  r = jx_skip_ind(r);
  if (is_VIRT(r) || !is_AP(FUN(r)) || jx_classify(eng, r) != JX_COPY)
    return false;
  if (limit > jx_max_limit) {
    /* A copy makes at most three entries: itself, and a reference for each field. */
    size_t cap = 3 * (size_t)JX_EXPLORE * limit + 2;
    uint32_t bits;
    /* The table is at most half full, counting the slots of dropped entries
     * (at most one per entry made). */
    for (bits = 4; (1u << bits) < 4 * cap; bits++)
      ;
    struct jx_entry *new_jx = MALLOC(cap * sizeof(struct jx_entry));
    struct jx_slot *new_tbl = CALLOC((size_t)1 << bits, sizeof(struct jx_slot));
    if (!new_jx || !new_tbl) {
      FREE_SZ(new_jx, cap * sizeof(struct jx_entry));
      FREE_SZ(new_tbl, ((size_t)1 << bits) * sizeof(struct jx_slot));
      return false;
    }
    if (jx) {
      size_t old_cap = 3 * (size_t)JX_EXPLORE * jx_max_limit + 2;
      FREE_SZ(jx, old_cap * sizeof(struct jx_entry));
      FREE_SZ(jx_table, ((size_t)1 << jx_table_bits) * sizeof(struct jx_slot));
    }
    jx = new_jx;
    jx_table = new_tbl;
    jx_table_bits = bits;
    jx_gen = 0;
    jx_max_limit = limit;
  }
  jx_limit = limit;
  jx_gen++;
  jx_nslots = 0;
  jx_n = 0;
  jx_copies = 0;
  jx_made = 0;
  jx_through = true;
  jx_keep_cycles = keep_cycles;
  (void)jx_visit(eng, r);
  jx_keep_cycles = false;
  jx_through = false;
  if (!jx_select())
    return false;
  /* What is not copied is a reference to the node as it was found. */
  for (int i = 1; i < jx_n; i++)
    if (jx[i].kind != JX_COPY)
      jx[i].orig = jx[i].ref;
  return true;
}
