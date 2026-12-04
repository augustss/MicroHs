# Assembly Evaluator (`evala`) Design & Implementation

## 1. Rationale

1. **JIT Interoperability:** MicroHs will eventually include a JIT that calls into and returns from the evaluator. Full control over the calling convention, register assignment, and stack layout makes transitions between interpreted and JITted code lightweight and uniform.
2. **Cheap Recursive Evaluation:** In C, recursive calls to `evali()` consume a large C stack frame, which forced the current continuation-marker design (`T_BININT1`/`2`, `T_UNINT1`, `T_BINDBL*`, `T_BINBS*`, `V_LOOKD`/`V_LOOKS`) on the pointer stack. In assembly, a recursive `bl L_evala` uses only 16 bytes on the C stack, letting strict primitives and `case` expressions call `L_evala` directly without pushing continuation markers, reloading the operator from the heap, or re-switching on the tag.
3. **Predictable Register Allocation:** Hot RTS state (`stack_ptr`, `stack_limit`, `glob_slice`, `bump_ptr`, `bump_end`, `case_arities`, and hot constants) is permanently pinned to callee-saved registers across recursive `L_evala` calls and assembly helpers, rather than relying on the C compiler not to spill or evict them.

### Scope, Targets, & Build Integration
- **Implemented:** **ARM64** (`src/runtime/eval_arm64.S`, Mach-O on macOS and ELF on Linux/BSD).
- **Planned:** **x86-64** (not yet implemented).
- **Standard Configuration Only:** `HAS_ASM` in `src/runtime/eval_asm_defs.h` is `1` only when `WANT_ASM=1` (default `1` in `src/runtime/unix/config.h`) and the standard runtime build holds: `BUMP_ALLOC=1`, `STACKOVL=1`, `WANT_OVERFLOW=0`, `EXTRASANITY=0`, no ASan/UBSan, and a supported toolchain/arch (not Emscripten, TCC, or MSVC). This keeps `eval_arm64.S` free of feature `#if` clutter.
- **Single Dispatcher & Runtime Discovery:** `src/runtime/eval_asm.S` includes the target `.S` file when `HAS_ASM=1` and expands to an empty object file when `HAS_ASM=0`, so build systems can always pass `eval_asm.S` unconditionally. The runtime exports `mhs_has_asm` (FFI `"has_asm"`), which `src/MicroHs/Main.hs` and `Tools/Install.hs` use to pass `eval_asm.S` (or `-DWANT_ASM=0` when disabled) to the C compiler.
- **Portable Fallback:** The C `evali()` in `src/runtime/eval.c` remains as the portable implementation (for other targets, sanitizers, `WANT_ASM=0`, and non-standard configs) and as the differential-testing reference oracle.

---

## 2. Register Model & C Transitions (ARM64)

### Pinned "Global" Registers
Inside `L_evala` and its assembly helpers, all 10 AAPCS64 callee-saved GPRs (`x19`–`x28`) are pinned (platform register `x18` is never touched):

| Register | Alias | Purpose |
|---|---|---|
| `x0` / `w0` | `rn` / `rn_w` | Current `NODEPTR` (entry argument & return value) |
| `x19` | `rstk` | Entry `rstack_ptr` for current `L_evala` invocation |
| `x20` | `rstack_ptr` | Pointer stack top (grows downward) |
| `x21` | `rstack_limit` | Pointer stack overflow limit |
| `x22` / `w22` | `rglob_slice` | Remaining reduction slice |
| `x23` | `rbump_ptr` | Bump allocator cursor |
| `x24` | `rbump_end` | Bump allocator limit |
| `x25` | `rdispatch` | Base of `L_evala_jt` 16-bit dispatch offset table |
| `x26` | `rcase_arities` | `&case_arities` |
| `x27` | `rdint_tag` | `DATA_TAG_INT` (`0xf`) |
| `x28` | `rdind_tag` | `DATA_TAG_IND` (`0xb`) |

(On x86-64, which has fewer callee-saved GPRs, a subset will live in registers vs. memory.)

### Switching Between C and Assembly
- **C → Assembly (`evali` in `eval_arm64.S`):** Saves `x19`–`x30`, loads the pinned global registers from C globals, invokes `bl L_evala`, normalizes the unwound spine to a single WHNF `NODEPTR` (`if (rstack_ptr != rstk) rn = rstk[-1]; rstack_ptr = rstk;`), flushes `rstack_ptr`, `rglob_slice`, `rbump_ptr`, `rbump_end` back to C globals, and returns.
- **Assembly → C (`EV_SAVE` / `EV_LOAD`):** Before calling any C function (`yield`, `gc_for`, `evalprimop`, `raise_rts_exn`, `stackerr`, `mhs_err`), `EV_SAVE` flushes `rstack_ptr`, `rglob_slice`, `rbump_ptr`, and `rbump_end` to C globals, and `EV_LOAD` reloads them on return. This is **required for `longjmp` safety**: `yield()` (`resched()`) and exceptions (`raise_exn()`) may `longjmp` out of C without returning to `L_evala`.
- **C fallback (`evalprimop` under `HAS_ASM`):** For primops still handled in C (`evalprimop()` in `eval.c`), strict operands (`BININT*`, `UNINT*`, `BININT64*`, `UNINT64*`, `BINFLT*`, `BINDBL*`, `UNFLT*`, `UNDBL*`, `BINBS*`) evaluate via `evali()` directly and jump straight to `evalprimret()` instead of pushing `T_BIN*2` markers.

---

## 3. `L_evala` Calling Convention & Return Contract

### Entry
- All pinned global registers are live.
- `rn` (`x0`) holds the `NODEPTR` to evaluate (real pointer, `D_IND`, or virtual tag).
- `rstk` (`x19`) is set to `rstack_ptr` (caller's `rstk` and `x30` are saved on `[sp]`).

### Exit (Unwound Spine)
On return, `L_evala` has updated evaluated redex nodes in place and returns with the **spine left unwound** on `rstack_ptr` and the **leftmost `fun` in `rn`**:

| Result Kind | `rn` on exit | `rstack_ptr` on exit |
|---|---|---|
| **Basic value** (`D_INT`, `D_DBL`, `D_FORPTR`, …) | Pointer to the value cell | Unchanged (`rstack_ptr == rstk`) |
| **Nullary constructor** (`C_k_0`) | Virtual `V_CONSTR` tag (`C_k_0`) | Unchanged (`rstack_ptr == rstk`) |
| **`n`-ary constructor** (`C_k_n e1 … en`) | Virtual `V_CONSTR` tag (`C_k_n`) | `n` AP cells pushed (`TOP(0)..TOP(n-1)` hold `e1..en` in `ARG`; `rstack_ptr + n == rstk`) |
| **Unsaturated function / PAP** (from `seq` or C `evali()`) | Leftmost function / combinator | Applied spine left on `rstack_ptr`; outermost WHNF cell is `rstk[-1]` |

### Implemented Coverage (`tags 0..89`)
- **Data & virtual tags (`0..22`):** All data nodes (`D_INT`..`D_TICK`) and `V_CONSTR` return immediately (`EVALA_RET`). `V_CONSTR` is checked directly with `BRANCH_IF_NOT_CONSTR` (`ASM_CONSTR_MASK`) in `V_CASED` / `V_CASES` without `V_LOOKD` / `V_LOOKS`. `D_IND` tests bit 0 before bit 1 (since `DATA_TAG_IND = 0xb` has both bits set).
- **Combinators (`24..42`):** `T_S`, `T_K`, `T_I`, `T_B`, `T_C`, `T_A`, `T_Y`, `T_SS`, `T_BB`, `T_CC`, `T_P`, `T_R`, `T_O`, `T_U`, `T_Z`, `T_K2`, `T_K3`, `T_K4`, `T_CCB`.
- **Strict `Int` / `Word` binops (30) & unops (6) (`43..78`):** `T_ADD`..`T_CTZ` via `L_eval_binint` / `L_eval_unint` and `DEF_ARITH_OP` / `DEF_CMP_OP` / `DEF_UNINT_OP` macros (with `L_evala_gobool` returning `V_CONSTR` directly for comparisons).
- **Control & IO (`79..82`):** `T_SEQ`, `T_IO_BIND` (shares `T_C`), `T_IO_THEN`, `T_IO_RETURN` (shares `T_P`).
- **Strict `ByteString` comparisons (`83..89`):** `T_BSEQ`, `T_BSNE`, `T_BSLT`, `T_BSLE`, `T_BSGT`, `T_BSGE`, `T_BSCMP` via `L_eval_binbs` (preserving `D_FORPTR` + `FP_BSTR` sanity checks), overlapping 8-byte/4-byte loads (`rev` + unsigned `cmp` for lexicographical order), and `L_evala_gobool`.
- **All other tags (`> 89`):** Dispatched to C via `L_evala_primop` (`EV_SAVE` → `evalprimop` → `EV_LOAD`).

---

## 4. GC, Stack Discipline, & Concurrency

- **Non-destructive GC:**
  - Raw unboxed `Int` values (`L_eval_binint`) are extracted immediately after the first `bl L_evala` and kept on `[sp]` across the second `bl L_evala`.
  - Boxed `NODEPTR`s (`L_eval_binbs`, `V_CASED`, `V_CASES`, combinators) stay rooted on `rstack_ptr`, and the redex `n` is reloaded from `rstack_ptr` after any recursive `bl L_evala`.
- **C stack depth:** Each recursive `bl L_evala` uses 16 bytes on `[sp]`, well within OS stack limits for MicroHs self-compilation (~1,800 depth).
- **Threads & exceptions:** `EV_SAVE` / `EV_LOAD` around every C call ensures `resched()` (`yield()`) and `raise_exn()` (`longjmp`) work transparently across deep `L_evala` call chains.

---

## 5. Combinator Dispatch & Microarchitecture Findings (Apple Silicon)

Benchmarking on Apple Silicon (`bin/mhs` compiling `MicroHs.Main`) established several key microarchitecture rules:

1. **16-bit offset jump table (`L_evala_jt`) wins:** Storing `.short L_op_... - L_evala` (2 bytes/entry in `__TEXT,__const` / `.rodata`, zero relocations) with a shared dispatch (`ldrh` + `add` + `br`) outperformed both an 8-byte pointer table and per-combinator threaded `NEXT` dispatch (threaded dispatch added ~2.6 KB `.text` with 0% cycle gain; `.p2align 4` on handlers hurt I-cache density by ~5%).
2. **Avoid mismatched 16-byte `stp`/`ldp` vs. 8-byte `str`/`ldr`:** Writing a 2-word heap cell with `stp` and reading a word with 8-byte `ldr` (or writing two 8-byte `rstack_ptr` pushes and popping with `ldp`) triggers ~15-cycle store-to-load forwarding stalls on Apple Silicon. Heap cells use `SETCELL` (two 8-byte `str`s), `rstack_ptr` uses 8-byte `ldr`/`str`, and `[sp]` matches `stp`/`ldp` or `str`/`ldr` widths.
3. **ByteString comparison fast paths:** Overlapping 8-byte and 4-byte loads beat a byte-by-byte tail loop on short identifiers (~10 bytes average in self-compile).

---

## 6. Assembly-ABI Helpers

- **Out-of-line `ALLOC1`/`ALLOC2`/`ALLOC3`:** Fast path checks `rbump_end - rbump_ptr` with zero taken branches; cold stubs at the bottom of `.text` call `L_bump_refill_asm`.
- **`L_bump_refill_asm`:** Scans `free_map` in assembly and refills `rbump_ptr`/`rbump_end` directly in registers, falling back to C `gc_for()` via `EV_SAVE`/`EV_LOAD` only when GC is needed.
- **Cold C-call trampolines:** `L_evala_yield`, `L_evala_primop`, `L_evala_stackovl`, `L_evala_raise_div0`, `L_evala_raise_ovf`, and `L_evala_err_*` live out-of-line after the hot evaluator.

---

## 7. JIT Integration (Future Work)

- A JITted function will be represented by a `D_JIT` data node (`ufun = MK_DATA_TAG(D_JIT)`) holding a code/descriptor pointer.
- JITted code will share the `L_evala` register convention, arity-check `rstack_ptr`/`rstk`, force strict arguments or `case` scrutinees via `bl L_evala`, and carry a `refs[]` table of embedded CAFs/literals so `mark()` pins them without relocating or patching RX pages under W^X.

---

## 8. Measured Code Size & Performance (ARM64)

- **Code size (`eval_asm.o` on macOS ARM64):** **7,260 B** `.text` + **237 B** `.const` = **7,497 B** total (up from 6,455 B before adding the 7 ByteString comparisons).
- **Measured benchmarks (interleaved 3-pair runs on Apple Silicon):**
  - **Self-compile (`MicroHs.Main`), C baseline → initial `evala`:** `13.79s → 12.56s` user (**-8.92%**), `66.133B → 60.143B` cycles (**-9.06%**), **-9.95% mutator time**, bit-identical `.comb`.
  - **Self-compile, + ByteString comparisons (`T_BSEQ`..`T_BSCMP`):** further **-1.27% to -1.51% cycles** (`60.49B → 59.67B`) and **-2.69% instructions** (-4.63B instructions across ~27.2M calls), bit-identical `.comb`.
  - **`Nfib`:** `1.43s → 1.12s` user (**-21.7%**), `45.59M → 55.61M nfib/s` (**+22.0%**), `6.727B → 5.302B` cycles (**-21.2%**).

---

## 9. Maintainability & Verification

- **Source format (`.S` with `cpp` + `.macro`):** `eval_arm64.S` uses `cpp` for `config.h`/`eval_asm_defs.h`, register aliases, and Mach-O (`__APPLE__`) vs. ELF wrappers (`SYM`, `LOAD_ADDR`, `RODATA_SECTION`, `FUNC_START`, `FUNC_END`), and multi-line `.macro`s (since `;` is a line comment on ARM64 Mach-O). No `.p2align` directives are placed between `L_evala:` and `L_evala_jt` targets so label differences assemble with zero relocations.
- **C/Assembly layout sync:** Sync warnings appear in both `eval_asm_defs.h` and `eval.c`, and `_Static_assert`s in `eval.c` verify tag values (`D_NONE..T_BSCMP`), bitmasks (`ASM_CONSTR_MASK`), and struct offsets/sizes (`node`, `case_arity`, `prim_res`, `forptr`, `bytestring`, `final`) at compile time.
- **Differential testing:** Verified with `WANT_ASM=1` and `-DWANT_ASM=0` across `tests/all.tests`, `tests/err.tests`, GC stress (`-H40K`), and bit-identical `.comb` output on self-compilation.

---

## 10. Compile / JIT Design & Open Issues

- **Runtime & Haskell skeleton:**
  - `D_JIT` (`TAG_D_JIT`, `uarg.uujit`) points to a writable C-heap `struct jit_desc` (`jd_code`, `jd_size`, `jd_next`, `jd_marked`, `jd_arity`, `jd_nrefs`, `jd_refs[]`) tracked on `all_jits` and `munmap`ped during GC sweep.
  - Code is mapped per function with `mmap(..., PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON | MAP_JIT)` + `sys_icache_invalidate` + `mprotect(..., PROT_READ | PROT_EXEC)` (W^X).
  - `evala_jit_helpers` in `.data` exports `L_evala`, `L_evala_top`, `L_evala_ret`, `L_evala_gobool`, `L_evala_yield`, `L_bump_refill_asm`, and `L_alloc1_slow` via `IO.jithelpers`; `IO.numtags` exposes `T_LAST_TAG` for building the primop tag table via `Mhs.Extract.tagName`; `IO.mkjit` constructs `D_JIT` nodes; `Mhs.Compile.compile :: a -> IO a` checks `IO.jithelpers /= nullPtr` and drives `Mhs.Reflect`.
  - **Initial combinator-style codegen baseline (`Mhs.Compile`):** Compiles reflected `Lam`/`Case`/`App`/`Con`/`Lit` graphs without unboxing or batched allocation (allocating each `AP` via `ALLOC1` and using `rstack_ptr` for intermediate GC safety):
    - `nfib 36`: `951 ms → 577 ms` (**1.65x faster**, `-39.3%` CPU time, `getCPUTime`).
    - `sumTree (mkTree 22)`: `180 ms → 117 ms` (**1.54x faster**, `-35.0%` CPU time, `getCPUTime`).
- **Planned optimizations (towards 2–3x+):**
  - **Evaluatedness & representation tracking:** Track in the compiler environment whether each binding/value is `Unknown` (unevaluated `NODEPTR`), `Evaluated` (WHNF `NODEPTR`), or unboxed in a register (`UnboxedInt`, etc.). For example, once `n` is evaluated in `nfib` for `n < 2`, `n` is known-evaluated, so `n - 1` and `n - 2` do not re-evaluate `n` or build `AP` thunks and immediately produce evaluated/unboxed values.
  - **Inline strict primops & branches:** Lower saturated strict primops (`+`, `-`, `<`, `==`, etc.) and boolean `Case` branches inline instead of allocating `AP` nodes and round-tripping through `L_evala`.
  - **Strictness propagation across `Let1`:** Strictness/demand must flow backward from the body of a non-recursive `Let1 x e b` to `e` (e.g. in `nfibLet`, `n1 = n - 1` is demanded immediately by `if n1 < 1`, so `n1` should be computed strictly/unboxed rather than built as a lazy `AP` thunk).
  - **Spilling & intermediate value storage (two-stack split):**
    - **Boxed values (`NODEPTR`s):** Short-lived pointers in GC-free stretches stay in scratch registers (`x8`, `x9`, ...); any boxed value live across a potential GC point (`bl L_evala`, `L_alloc1_slow`, `Let1`, `Case` arms) lives on `rstack_ptr` (`x20`), which GC scans.
    - **Unboxed values (`Int`, `Int64`, `Double`, etc.):** Kept in registers when available and spilled to a 16-byte-aligned frame on the C stack (`sp`) — never on `rstack_ptr`, since `mark()` treats `rstack_ptr` slots as `NODEPTR`s. `sp` spill slots are preserved across `bl L_evala` / `bl L_alloc1_slow` and unwound cleanly on `longjmp` (exceptions/yields). The same two-stack split applies to a future x86-64 backend (`rstack_ptr` vs. `rsp`).
  - **Batched `ALLOCk` & contiguous-block fast-path with slow-path fallback:** For a block allocating `k` `AP` cells, emit a single `rbump_end - rbump_ptr >= k * 16` check at the top of the block, build the `AP` DAG directly at `[rbump_ptr, #i * 16]` using only 2 scratch registers (`x8`, `x9`, avoiding `rstack_ptr` spills and keeping register pressure low for future x86-64 support), and advance `rbump_ptr` once. An out-of-line slow path duplicates the block using per-cell `ALLOC1` + `rstack_ptr` so fragmented heaps never false-OOM. *(Note: we will also want runtime counters for fast-path vs. slow-path hits once we have a real workload to measure.)*
- **Tail-call vs. sub-evaluation helpers:**
  - `L_op_D_JIT` enters `jd_code` via `br x2` inside an active `L_evala` frame. JIT code must use `bl L_evala` for strict sub-evaluations that return to JIT code, and `br L_evala_top` (or `br L_evala_ret`) for tail calls so the C stack (`sp`) stays balanced.
- **Preserving source for `reflect` / `extract` / serialization:**
  - `struct jit_desc` should store a `NODEPTR jd_orig` (marked by `mark()`, or `NIL` if synthesized without source) pointing to the original combinator/`AP` graph.
  - This lets `Mhs.Extract`, `Mhs.Reflect`, `printrec` serialization, and C-evaluator fallback inspect or run the original graph without decoding machine code. Trade-off: `jd_orig` keeps the original `AP` graph alive as long as the `D_JIT` node is live; if heap retention matters later, a compact serialized combinator `ByteString` or `NIL` can be used instead.
- **Secondary unboxed entry point for basic-value functions:**
  - Functions that take/return basic unboxed values (`Int`, `Int64`, `Double`, `Word`, `Bool` — e.g., `nfib`) can expose a second entry point in `jit_desc` that accepts unboxed arguments in registers and returns the unboxed result in a register (`x0` / `d0`), avoiding `D_INT`/`D_DBL` node allocation and `L_evala` unwind overhead on known/recursive calls.
  - Considerations for this fast entry point:
    - **Strictness & arity:** Only usable at known-arity call sites (such as self-recursion or saturated direct calls) where arguments are already evaluated or forced by the fast entry; unknown/curried calls still enter `jd_code` via `L_evala`.
    - **Slice / preemption & stack overflow:** Tight recursive fast-path loops bypass `L_evala_top`, so they must still check stack bounds and decrement/check `rglob_slice_w` (yielding if needed) so concurrency and stack-overflow detection continue to work.
    - **GC & exceptions:** Any call out to allocation/GC must keep live `NODEPTR`s on the eval stack (`rstack_ptr`), and any path that raises a runtime exception must `EV_SAVE` before calling C.
