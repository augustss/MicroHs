# The MicroHs Assembly Evaluator and JIT Compiler

MicroHs executes combinator graphs using a small runtime (`src/runtime/eval.c`).
On supported 64-bit Unix platforms (ARM64 and System V x86-64), the runtime also
includes a hand-written assembly evaluator and an in-runtime JIT compiler that
compiles hot combinator graphs directly to native machine code.

Compiled code and interpreted code share the exact same heap representation,
value tags, evaluation stack, garbage collector, and green-thread scheduler, so
compiled and interpreted functions call each other freely and preserve identical
laziness, sharing, exception, and concurrency semantics.

---

## 1. Enabling and Building

The assembly evaluator is enabled by `HAS_ASM` in `src/runtime/eval_asm_defs.h`
when `WANT_ASM=1` (the default on supported Unix targets) and the standard
configuration holds (`BUMP_ALLOC=1`, `STACKOVL=1`, `WANT_OVERFLOW=0`,
`EXTRASANITY=0`, no sanitizers, on `__aarch64__` or System V `__x86_64__`).
`WANT_JIT` follows `HAS_ASM`.

The key files in `src/runtime/`:

| File | Role |
| :--- | :--- |
| `eval_asm.S` | Architecture dispatcher; expands to an empty object file when `HAS_ASM=0`. |
| `eval_arm64.S` | ARM64 assembly evaluator (`evali` / `L_evala`) and JIT runtime helpers. |
| `eval_x86_64.S` | System V x86-64 assembly evaluator (`evali` / `L_evala`) and JIT runtime helpers. |
| `eval_asm_defs.h` | `HAS_ASM` guard, per-arch header dispatch, and derived tag macros. |
| `eval_asm_defs_{arm64,x86_64}.h` | Checked-in struct offsets, sizes, and enum tag constants. |
| `gen_asm_defs.c` | Manual generator (`make gen-asm-defs`) for the per-arch headers; verified by `_Static_assert`s in `eval.c`. |
| `extract.c` | Extracts the combinator subgraph of an evaluated function value from the heap. |
| `jit.c` | Architecture-independent JIT pipeline: decompilation, lambda lifting, codegen, block expansion. |
| `jit_arm64.c` | ARM64 machine-code backend and `+RTS -dj` disassembler. |
| `jit_x86_64.c` | Baseline x86-64 + SSE2 machine-code backend and `+RTS -dj` disassembler. |

On the Haskell side, `Mhs.Compile` (`lib/Mhs/Compile.hs`) exposes `compile :: a -> a`,
`compileIO :: a -> IO a`, and `compileDebug :: Int -> a -> a` (which takes a debug
output bitmask: `1` extracted, `2` decompiled, `4` commuting case, `8` lambda lift,
`16` abstract assembly, `32` assembly + machine code), backed by the `compile`
primitive (`T_COMPILE`).
In runtimes without a JIT, `compile` is the identity function and `+RTS -j` is a
no-op.

---

## 2. How the Assembly Evaluator Works

`evali(struct engine *eng, NODEPTR n)` saves C callee-saved registers, loads the
engine's hot state from the fixed-layout prefix at offset 0 of `struct engine`,
calls the assembly-ABI evaluator `L_evala`, normalizes any unwound spine back to
a single WHNF `NODEPTR`, and flushes mutable state back to `eng`.

### Register Conventions

`L_evala` keeps the hottest evaluator state in callee-saved registers and flushes
only the mutable subset (`stack_ptr`, `bump_ptr`, `bump_end`, and on ARM64
`glob_slice`) via `EV_SAVE` / `EV_LOAD` around C calls (which is required for
GC and `longjmp`-based exceptions/rescheduling):

| Purpose | ARM64 (`eval_arm64.S`) | x86-64 (`eval_x86_64.S`) |
| :--- | :--- | :--- |
| Current `NODEPTR` (`rn`) | `x0` | `rax` |
| `struct engine *eng` (`reng`) | `x26` | `rbp` |
| Entry stack frame (`rstk`) | `x19` | `r12` |
| Eval stack pointer (`rstack_ptr`) | `x20` | `rbx` |
| Eval stack limit (`rstack_limit`) | `x21` | `r13` |
| Bump cursor / end (`rbump_ptr`/`rbump_end`) | `x23` / `x24` | `r14` / `r15` |
| Remaining slice (`rglob_slice`) | `w22` | `[rbp + ASM_ENG_GLOB_SLICE]` |
| Dispatch table / tag constants | `x25` (`L_evala_jt`), `x27` (`D_INT`), `x28` (`D_IND`) | RIP-relative `L_evala_jt`, immediates |
| Scratch / JIT temps | `x1`, `x2`, `x8`–`x11` | `rdi`, `rsi`, `r8`–`r11`, `rcx`, `rdx` |

The hot unwind loop chases `AP` spines onto `rstack_ptr`, short-circuits `D_IND`
indirections in place, dispatches virtual combinators through a compact relative
jump table (`L_evala_jt`, zero runtime relocations), allocates heap cells inline
from `[rbump_ptr, rbump_end)` with out-of-line slow paths (`L_alloc1_slow`..`L_alloc3_slow`,
`L_bump_refill_asm`), and calls out to C (`evalprimop`) for rare/complex primitives.
The strict binary and unary primitives on `Int`, `Int64`, `Float`, and `Double`
evaluate their arguments with a direct `L_evala` call and are done in assembly.
They come from the same macros (`DEF_EVAL_BIN`, `DEF_INT_OPS`, `DEF_FP_OPS`),
which take the data tag of the type.

When `L_evala_data` encounters a `D_JIT` node, it loads `struct jit_desc *` into
`JR_R1` (`x1` / `rdi`) and jumps directly to `jd->jd_code`.

---

## 3. The JIT Compilation Pipeline

In a combinator graph, functions are created dynamically as partial applications
(for example, an overloaded function applied to a type-class dictionary, or a
bracket-abstracted local lambda applied to its free variables). The JIT therefore
compiles *runtime function values* rather than static top-level definitions.

There is no garbage collection during compilation: the caller ensures at least
`JC_MAX_NODES` free cells are available beforehand, and compilation never
evaluates anything. If any limit is hit or an unsupported construct is
encountered, compilation aborts cleanly via `longjmp(jc_failed)` and returns the
original node untouched.

### Step 1: Graph Extraction (`src/runtime/extract.c`)
Starting from an evaluated function node `f`, `jx_extract` walks the reachable
partial-application subgraph (up to `JC_LIMIT = 4000` application nodes):
- Partial applications (`AP` spines whose head combinator has fewer arguments
  than its arity) are copied as code.
- If a node is already a `D_JIT` node, extraction follows its `jd_orig` pointer
  (unless it is recursive), allowing non-recursive callees to be inlined and
  specialized together.
- Extraction stops at:
  - **redexes** (unevaluated thunks, including `error` calls),
  - **WHNF values** (data values, saturated constructors, foreign pointers),
  - **cycles** (which become recursive definitions), and
  - **depth/size cutoffs**.
- Nodes where extraction stopped become references stored in `jd_refs[]` of the
  resulting `struct jit_desc` (scanned and updated by GC).

### Step 2: Program Construction & Symbolic Decompilation (`jit.c`: `jc_prog`, `jc_dec`, `jc_cc`)
- Shared subgraphs with more than `JC_INLINE = 10` application nodes become
  named definitions (`struct jc_def`); smaller shared nodes are inlined.
- Combinator expressions (`S`, `K`, `I`, `B`, `C`, `S'`, `B'`, `C'`, `P`, `R`,
  `O`, `U`, `Z`, `Y`, `K2..K4`, `C'B`, `V_CASED`, `V_CASES`, `V_CONSTR`,
  primops) are symbolically reduced into a first-order lambda calculus
  (`struct jc_exp`: variables, lambdas, applications, literals, primitives,
  constructors, `case`, non-recursive `let`, recursive `letrec`, FFI, ticks).
- A commuting-conversion pass (`jc_cc`) pushes an outer `case` into the branches
  of an inner `case` scrutinee when profitable, eliminating intermediate
  constructor allocations.

### Step 3: Lambda Lifting (`jc_lift_tail`, `jc_lifted_fun`)
- Code generation handles `case`, `let`, and `lambda` in tail position directly;
  non-tail lambdas, cases, and lets are lambda-lifted into separate compiled
  functions taking their free variables as parameters.
- Mutually recursive definitions are compiled via forwarding stubs (`jc_mkstub`)
  whose `jd_refs[0]` is patched once the target function is compiled.
- Every lifted function also gets a reconstructed combinator graph (`jc_graph`)
  stored in `jd_orig` so it can be serialized and re-extracted later.

### Step 4: Block IR & Code Generation (`jc_tail`, `jc_expr`, `jc_unbox`)
`jc_fun` compiles each function into a list of high-level blocks (`enum jc_bop`):
- **Entry & stack discipline:** Computes the maximum stack depth (`max_push`)
  and emits a single `CHECK_STACK` and `CHECK_ARITY` at function entry (avoiding
  per-push overflow checks in the body).
- **Self-tail-call loops:** Tail-recursive functions with `arity > 0` get a
  `SELF_LOOP_PROLOGUE` that moves arguments into direct stack slots and jumps
  back to the loop header on recursive tail calls, checking `SLICE_CHECK` each
  iteration so infinite loops remain preemptible.
- **Unboxed arithmetic & comparisons:** Expressions producing `Int`, `Word`,
  `Char`, `Int64`, `Word64`, `Double`, or `Float` are kept unboxed in registers
  across arithmetic, shifts, conversions, strict `let` bindings, and `case`
  scrutinees, boxing only when a value must be returned or stored in a heap
  cell. Strict intermediate values that must survive an evaluation are spilled
  onto the C stack (`JB_SAVE`).
- **Batched bump allocation:** Lazy graph construction (`ALLOC_BLOCK n`) checks
  `rbump_end - rbump_ptr >= n * 16` once, fills all `n` cells directly at
  `[rbump_ptr + k*16]`, and advances `rbump_ptr` once. An out-of-line slow
  block falls back to per-cell `MKAP`/`BOX` when a refill or GC is needed.
- **Inline WHNF constructor peek (`JB_EVAL_CONSTR`):** Variable `case`
  scrutinees check inline whether the node is already a `V_CONSTR` (or a single
  `D_IND` to one) before falling back to `L_jit_evala`.
- **Direct tail calls (`JB_TAIL_JIT`):** Tail calls to known compiled `D_JIT`
  functions push any spine cells, decrement the slice counter, and branch
  directly to the callee's `jd_code`.
- **Direct value/constructor returns:** Returning a value or saturated
  constructor overwrites the redex in place and returns via `EVALA_RET` without
  re-entering `L_evala_top`.

### Step 5: Abstract Machine Expansion & Backends (`jc_expand`, `jit_arm64.c`, `jit_x86_64.c`)
`jc_expand` lowers each block into instructions (`struct jc_insn`,
`enum jc_iop`) for a simple register machine using the evaluator's registers.
Each architecture backend implements `ja_assemble` (returning assembled bytes
and populating byte offsets `ja_offs[]` for checkpoint site tables) and
`ja_list_insn` / `ja_list_pool` (for `+RTS -dj` disassembly):

- **ARM64 (`jit_arm64.c`):** Fixed 32-bit instructions, `movz`/`movn`/`movk`
  for ≤2-instruction constants and an 8-byte-aligned literal pool for larger
  constants. Pre-reserves the destination address in `jit_chunks` before Pass 1
  so `JI_CALL_ABS`/`JI_JMP_ABS` emit single 4-byte PC-relative `bl`/`b` (±128 MB)
  with automatic literal-pool + `blr`/`br` fallback.
- **x86-64 (`jit_x86_64.c`):** Baseline x86-64 + SSE2 only (no AVX/BMI/POPCNT
  required). Simple 2-pass byte assembler with always-`rel32` internal branches,
  no literal pool (`movabs` / `mov imm32`), NaN-safe `ucomisd`/`ucomiss` branch
  sequences, IEEE-754 SSE2 `uint64`→FP conversion, `INT64_MIN % -1` SIGFPE guard
  in `JI_SREM`, and pre-reserved 5-byte `call`/`jmp rel32` (±2 GB) with `movabs`
  fallback.

---

## 4. Executable Memory, W^X, and Multi-Engine Safety

Compiled code lives in `struct jit_chunk` slabs (`JIT_CHUNK` = 1 MB, 16-byte
aligned entries) owned per `struct engine` (`eng->jit_chunks`):

- **macOS (`__APPLE__`):** Allocates chunks with `MAP_JIT` (`PROT_READ | PROT_WRITE | PROT_EXEC`),
  toggles per-thread write protection with `pthread_jit_write_protect_np(0/1)`
  around `memcpy`, and flushes I-cache with `sys_icache_invalidate`.
- **Linux / other Unix:** Hints `mmap` near `evala_jit_helpers[0]` (+512 MB on
  x86-64, +32 MB on aarch64) so helpers and JIT chunks stay within direct-branch
  range. New chunks start `PROT_READ | PROT_WRITE`; during a compilation batch
  (`jit_compile_ex`), only newly touched pages are marked `RW`, and
  `jit_code_finish_write` flips them back to `PROT_READ | PROT_EXEC` once per
  batch (strict W^X with minimal `mprotect` syscalls and TLB shootdowns).
- **Multi-engine concurrency (`WANT_ENGINES=1`):** The compiler scratch state
  in `extract.c`/`jit.c` is protected by a global `jit_mtx` acquired around
  `jit_compile_ex`. All allocations under `jit_mtx` fail gracefully via
  `jc_fail` (never calling `ERR()` while locked), and `jit_code_finish_write`
  runs after releasing `jit_mtx`. Each engine has its own `all_jits` list and
  `jit_chunks`, which are freed in `free_engine_ex`.

---

## 5. Concurrency and On-Demand `resched()` Checkpointing

MicroHs green threads do not have per-thread saved C stacks: when a thread yields
or blocks (e.g., on `takeMVar`, `threadDelay`, safe FFI, or slice exhaustion),
`resched()` discards both the C stack and the eval stack via
`longjmp(eng->sched, mt_resched)` and later resumes the thread by re-evaluating
its root graph `mt->mt_root`.

Interpreted combinators update graph redexes incrementally, so discarding the
stacks is safe. JIT code, however, holds intermediate evaluation state across
calls to `L_evala` and inside self-loops; simply discarding the stacks would
either livelock or duplicate side effects.

To keep the fast path cheap while preserving exact concurrency semantics, MicroHs
uses **on-demand C-stack frame checkpointing**:

1. **Lightweight call-site framing (`struct jit_frame`, 48 bytes):**
   - Every JIT-to-evaluator call goes through `L_jit_evala`, which pushes a
     48-byte `struct jit_frame` on the C stack sharing `[saved_rstk, ret_pc]` at
     offsets `+0/+8` with `L_evala`'s normal frame, links it onto
     `eng->jit_frame_top`, and branches directly into `L_evala_top`.
   - Because `EVALA_RET` returns directly to the JIT caller, `call`/`ret` stay
     1:1 paired (avoiding CPU Return Stack Buffer doubling).
   - Right after the call, the JIT emits `JI_UNLINK_JF` to restore
     `eng->jit_frame_top` via pinned `reng` and pop the remaining 32 bytes.
   - Self-loop slice yields go through `L_jit_yield_loop`, which links the same
     frame with `jf_arg = NIL`.
2. **Site metadata (`struct jit_site`):**
   - For each `L_jit_evala` and `L_jit_yield_loop` site, `jc_fun` records
     `(js_ret_off, js_resume_off, js_depth, js_cpush, js_flags)` in `jd->jd_aux`.
3. **Materializing frames only on `resched()` (`jit_checkpoint_frames`):**
   - Before `resched()` unwinds the stacks, if `eng->jit_frame_top != NULL`,
     `jit_checkpoint_frames` walks active frames innermost-to-outermost, locates
     each frame's `D_JIT` node on the eval stack, and matches `jf_ret_pc`
     against `jd->jd_aux`:
     - **Self-loop yield (`JSF_YIELD`):** Overwrites the redex with
       `(((self a_0) ... a_{arity-1}))`.
     - **Suspended `L_jit_evala` call:** Allocates a zero-code continuation
       `struct jit_desc` (`jd_code = L_jit_resume`, `jd_size = 0`) capturing the
       function's live eval-stack slots plus any `JB_SAVE` unboxed C-stack words
       (boxed as `D_INT64`, which GC never interns), and overwrites the redex
       with `k c` (or `k c a_1 ... a_n` when arguments live on the spine).
4. **Resuming (`L_jit_resume`):**
   - When the thread is rescheduled and evaluates the redex, `L_jit_resume`
     checks stack and arity, extracts `c`, pushes the saved slots and C-stack
     words, and jumps straight to `resume_pc` inside the original JIT function.
5. **GC & exceptions:** `gc()` marks `jf->jf_arg` in `eng->jit_frame_top`;
   `T_CATCHR` saves/restores `eng->jit_frame_top` across exception handlers.

---

## 6. Automatic Hot-Node JIT (`+RTS -j`)

When run with `+RTS -j[N[,T]] -RTS` (default `N = 1000` reductions per sample,
`T = 8` hits):

- Whenever the sample countdown reaches zero, `slice_end` inspects up to 32
  nodes down the current spine looking for the outermost recurring candidate
  (partial application) and updates a fixed-size open-addressed frequency table
  (decrementing on collision so hot nodes win).
- When a candidate reaches `T` hits, `jit_hot` compiles it with
  `jit_compile_ex` (with `no_ticks = true` so profiled code keeps accurate
  tick counts) and overwrites the hot node with a `D_IND` pointing to the new
  `D_JIT` node.
- If the hot node is currently on the evaluation stack (or heap headroom is low),
  compilation is deferred or the thread is rescheduled cleanly so the live spine
  is never corrupted.

---

## 7. GC and Serialization

- **`struct jit_desc`** lives in the C heap (writable) so GC can mark and
  short-circuit `jd_refs[]` and `jd_orig` without touching read-execute code
  pages. Unmarked `jit_desc` entries are swept after GC, returning freed code
  slots and `munmap`ping empty `jit_chunk`s.
- **Serialization (`System.IO.Serialize`):** A `D_JIT` node is never serialized
  as machine code; instead the serializer follows `jd_orig` and writes the
  original (or reconstructed) combinator graph, making `.comb` and `.pkg` files
  completely architecture-independent.
