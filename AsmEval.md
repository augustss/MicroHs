# Assembly Evaluator (`evala`) Design

## 1. Rationale

1. **JIT Interoperability:** MicroHs will eventually include a JIT that calls into and returns from the evaluator. Full control over the calling convention, register assignment, and stack layout makes transitions between interpreted and JITted code lightweight and uniform.
2. **Cheap Recursive Evaluation:** In C, recursive calls to `evali()` consume a large C stack frame, which forced the current continuation-marker design (`T_BININT1`/`2`, `T_UNINT1`, `T_BINDBL*`, `T_BINBS*`, `V_LOOKD`/`V_LOOKS`) on the pointer stack. In assembly, a recursive `bl evala` / `call evala` uses only 1–2 words on the C stack (16 bytes on ARM64 for alignment), letting strict primitives and `case` expressions call `evala` directly without pushing continuation markers, reloading the operator from the heap, or re-switching on the tag.
3. **Predictable Register Allocation:** Hot RTS state (`stack_ptr`, `bump_ptr`, `bump_end`, etc.) can be permanently pinned to registers across recursive `evala` calls and assembly helpers, rather than relying on the C compiler not to spill or evict them.

### Scope & Targets
- **Architectures:** ARM64 and x86-64 only (Clang/GCC toolchains on macOS, Linux, BSD, and MinGW).
- **Standard Configuration Only:** `evala` is only enabled for the standard runtime build (`BUMP_ALLOC=1`, `STACKOVL=1`, `WANT_OVERFLOW=0`, `EXTRASANITY=0`, `MAXSTACKDEPTH=0`), avoiding feature `#if` clutter in the assembly.
- **Portable Fallback:** The C `evali()` in `src/runtime/eval.c` remains as the portable implementation (for other targets, MSVC, WASM, ASan/UBSan, and any non-standard configuration) and as the differential-testing reference oracle.

---

## 2. Register Model & C Transitions

### Hot "Global" Registers
Inside `evala`, JITted code, and assembly helpers, the hot RTS globals are held in pinned (preferably callee-saved) registers rather than memory:

- `rstack_ptr` — pointer stack top (`stack_ptr`)
- `rstack_limit` — pointer stack overflow limit (`stack_limit`)
- `rglob_slice` — remaining reduction slice (`glob_slice`)
- `rbump_ptr` — bump allocator cursor (`bump_ptr`)
- `rbump_end` — bump allocator limit (`bump_end`)
- `rstk` — entry `rstack_ptr` for the current `evala` invocation (saved across recursive calls)
- Arch-optional registers (e.g., dispatch table base, `eval_state` base pointer)

Which subset lives in registers vs. memory is architecture-dependent:
- **ARM64** has 10 callee-saved GPRs (`x19`–`x28`), easily accommodating the full set.
- **x86-64** has fewer callee-saved GPRs (`rbx`, `rbp`, `r12`–`r15`), so the exact register vs. memory split will be decided during the x86-64 port.

### Switching Between C and Assembly
- **C → Assembly (`evali` wrapper):** A thin C-ABI entry point saves C callee-saved registers, loads the pinned global registers from C globals, calls `evala`, normalizes the result to a single WHNF `NODEPTR` (see §3), writes the global registers back to C globals, and returns.
- **Assembly → C (`yield`, `gc_for`, `evalprimop`, `raise_rts`, `stackerr`):** Before calling any C function, the pinned global registers are flushed back to C globals and reloaded on return. This is **required for `longjmp` safety**: `yield()` (`resched()`) and exceptions (`raise_exn()`) may `longjmp` out of C without returning to `evala`, so `bump_ptr`/`bump_end`, `stack_ptr`, and `glob_slice` must be current in memory before the call.
- A single shared C-call trampoline avoids duplicating save/reload sequences throughout `evala`.

---

## 3. `evala` Calling Convention & Return Contract

### Entry
- All pinned global registers are live.
- `rn` holds the `NODEPTR` to evaluate (may be a real pointer, a `D_IND`, or a virtual tag).
- `rstk` is set to the current `rstack_ptr` (with the caller's `rstk` and return address saved on the C stack).

### Exit (Unwound Spine)
On return, `evala` has updated the evaluated redex node(s) in place, and returns with the **spine left unwound** on `rstack_ptr` and the **leftmost `fun` in `rn`**:

| Result Kind | `rn` on exit | `rstack_ptr` on exit |
|---|---|---|
| **Basic value** (`D_INT`, `D_DBL`, `D_FORPTR`, …) | Pointer to the value cell | Unchanged (`rstack_ptr == rstk`) |
| **Nullary constructor** (`C_k_0`) | Virtual `V_CONSTR` tag (`C_k_0`) | Unchanged (`rstack_ptr == rstk`) |
| **`n`-ary constructor** (`C_k_n e1 … en`) | Virtual `V_CONSTR` tag (`C_k_n`) | `n` AP cells pushed (`TOP(0)..TOP(n-1)` hold `e1..en` in their `ARG` fields; `rstack_ptr + n == rstk`) |
| **Unsaturated function / PAP** (only from `seq` or C `evali()` on a function) | Leftmost function / combinator | Applied spine left on `rstack_ptr`; outermost WHNF cell is `rstk[-1]` |

### Consequences
- **`V_CONSTR` and `D_INT`..`D_WEAK`:** All become a plain `ret` in `evala`.
- **No `V_LOOKD` / `V_LOOKS`:** `V_CASED` and `V_CASES` leave the case spine on `rstack_ptr`, save `m` (or table entry) on the C stack, and call `bl evala` on the scrutinee. On return, `rn` already holds `C_k_n` and `TOP(0)..TOP(n-1)` hold the fields; the case selects the arm directly without `V_LOOKD`/`V_LOOKS` dispatch. Tail-position `case` pops before jumping to the arm (O(1) C stack); only scrutinee-nested `case` consumes C stack.
- **No `T_BININT1/2`, `T_UNINT1` (etc.):** Strict primitives call `bl evala` on each operand directly. Because the return address already knows the operator, there is no continuation marker push, no `FUN(TOP(1))` reload, and no secondary operator switch.
- **Single-WHNF callers (`evali()` wrapper, `T_SEQ`):** If `rstack_ptr != rstk`, recover the outermost WHNF node via `rn = rstk[-1]; rstack_ptr = rstk;`.

---

## 4. GC, Stack Discipline, & Concurrency

### Primary Plan: Non-Destructive GC
GC continues to run in place without blowing the stack:
- **Unboxed values across `bl evala`:** For `Int`, `Double`, `Int64`, `Float32`, unbox the raw value immediately after the first `bl evala` and save the raw scalar on the C stack across the second `bl evala`. GC does not need to scan the C stack.
- **Boxed `NODEPTR`s across `bl evala` or allocation:** Live heap pointers (in both `evala` and JITted code) must remain on the pointer stack (`rstack_ptr`), which GC already marks.
- **C stack depth:** On ARM64, hardware 16-byte `sp` alignment makes each recursive `evala` frame 16–32 bytes (~30–60 KB at MicroHs self-compile depth of ~1,800). A cheap `sp` limit check can be added if needed to guard against pathological left-nested expressions.

### Alternative Considered: Blowing the Stack on GC
Clearing the pointer/C stack and restarting from the thread root via `longjmp(sched, mt_resched)` on GC (as `yield()`/`resched()` already does) would eliminate the need to track live roots across GC points, **but requires care**:
- A JITted allocating loop that does not update a heap root between iterations could discard partial work on GC and restart from the beginning, risking an infinite GC livelock if the loop allocates more than a heap's worth of cells.
- C→Haskell FFI callbacks and `rnf()` cannot safely `longjmp(sched)` past their C callers.

Keeping GC non-destructive avoids both hazards with minimal overhead (spilling only live boxed `NODEPTR`s to `rstack_ptr`).

### Threads & Exceptions
`resched()` and `raise_exn()` already unwind the C stack via `longjmp` and restart rescheduled threads from their graph roots. As long as redex updates stay semantically sound and pinned global registers are flushed before any C call that may `gc()` or `longjmp()`, recursive `bl evala` works seamlessly with existing threads and exception handlers.

---

## 5. Combinator Dispatch (To Experiment)

Several dispatch mechanisms should be benchmarked on the self-compile workload once `evala` is up:
- **Direct code-pointer table:** 8 bytes/entry (`ldr reg, [rtbl, tag, lsl #3]; br reg`) vs. Clang's current 16-bit offset table.
- **Fixed-stride inline code table:** e.g. 32- or 64-byte slots per tag (`add reg, rtbl, tag, lsl #5; br reg`) — avoids the table load altogether and lets small combinators (`I`, `K`, `A`, `U`, `D_*`, `V_CONSTR`) execute entirely inside their slot.
- **Per-combinator tail dispatch (threaded dispatch):** Giving the hottest combinators their own inline unwind+dispatch `br` so the CPU's indirect branch predictor sees a distinct PC per combinator rather than aliasing all reductions onto one `br`.
- **Slice check placement:** Potentially checking `--rglob_slice` only at selected points (e.g., allocating combinators, `V_CASED`, `T_Y`, or unwind) rather than every combinator step.

---

## 6. Assembly-ABI Helpers

Small runtime helpers called from `evala` and JITted code should use the assembly calling convention (keeping global registers live in place) rather than paying C-ABI save/restore overhead:
- **`bump_refill`:** Scans `free_map` using scratch registers and updates `rbump_ptr`/`rbump_end` directly in registers; only transitions to C when `gc_for()` is actually needed.
- **Allocation slow paths (`alloc1`/`alloc2`/`alloc3`):** Call the assembly `bump_refill` directly, keeping the hot combinator bodies small.
- **Error / yield / C-primop trampolines:** Out-of-line cold stubs that handle the C-ABI transition once.

### Profile-Guided Primop Promotion
Some primitives currently handled in C (`evalprimop()` / `evalprimret()`) may be worth promoting directly into `evala` based on profiling — especially ops that currently pay multiple `EV_SAVE`/`EV_LOAD` C-ABI round-trips per call.

On the compiler self-compile benchmark (`39.5M` `evalprimop` calls, `54.8M` `evalprimret` calls — `99.997%` of which are `binbs1`/`binbs2`):

| Primop | `evalprimop` calls | Share | Notes |
|---|---:|---:|---|
| `bs==` (`T_BSEQ`) | 18.72M | 47.4% | + 2× `evalprimret` → **56.2M** C transitions; unequal-length / pointer-equal cases need no `memcmp` |
| `bscmp` (`T_BSCMP`) | 8.06M | 20.4% | + 2× `evalprimret` → **24.2M** C transitions |
| `IO.ccall` | 2.33M | 5.9% | Stays in C |
| `A.read` (`T_ARR_READ`) | 2.16M | 5.5% | Tiny to inline in `evala` (`bl evala` × 2 + bounds check + load) |
| `bsappchar` / `bsappbyte` | 3.22M | 8.2% | Fast path in `evala` possible if profiling warrants |
| `IO.lazyBind` | 1.42M | 3.6% | Small combinator-like reduction |

Promoting just `bs==` and `bscmp` (and optionally `A.read`) into `evala` via `bl evala` would eliminate **>80M C-ABI transitions** on self-compile (~68% of `evalprimop` and ~98% of `evalprimret`). Final selection should be guided by profiling across target workloads (including FP/Int64-heavy code).

---

## 7. JIT Integration

### Execution Model
- A JITted function is represented by a `D_JIT` data node (`ufun = MK_DATA_TAG(D_JIT)`) holding a pointer to its code/descriptor.
- When `evala` unwinds to a `D_JIT` node, it jumps directly to the entry point.
- The JITted code behaves just like a built-in combinator:
  - Uses the same pinned global registers (`rstack_ptr`, `rbump_ptr`, `rbump_end`, `rstk`, etc.).
  - Checks arity against `rstack_ptr`/`rstk` and returns via `ret` if under-applied.
  - Forces strict arguments or `case` scrutinees with `bl evala` (benefiting directly from the unwound constructor return convention).
  - Jumps back into `evala` (or tail-calls another combinator/JIT entry) when done.

### Free Variables, Heap References, & GC
- **Lambda lifting:** JITted functions are lambda-lifted so ordinary free variables are passed through regular AP nodes on `rstack_ptr`. The only heap pointers embedded in JITted code are **CAFs and literals**.
- **Reference table for GC:** Together with the code pointer, each JIT descriptor carries a table of heap `NODEPTR` references (`refs[]`) that `mark()` traces so GC never collects CAFs or literals referenced by live JITted code (and optionally the original `NODEPTR` for debugging/serialization).
- **W^X and `indir()` interaction:** Because MicroHs's GC is non-moving, absolute pointers in JITted code never relocate. However, `mark()` normally calls `indir()` to short-circuit `D_IND` cells (and replaces small `D_INT` cells with `D_IND -> intTable[...]`). Under W^X (executable pages are read+execute, not writable during GC):
  - **Absolute pointers in RX code:** `mark()` must **pin** each `refs[i]` cell itself (mark the cell used *before* following `D_IND`, without bypassing it) so a CAF cell that turns into a `D_IND` is never swept while JITted code still holds its address.
  - **Writable literal pool (optional alternative):** Storing `refs[]` in a writable (RW) page (e.g., the heap descriptor or a paired RW data page at a fixed PC-relative offset from the RX code page) would allow `mark()` to run `indir()` on the pool entries and short-circuit evaluated CAFs automatically, at the cost of an extra load / RW-page layout.

---

## 8. Estimated Code Size

For reference, below is the measured ARM64 instruction breakdown of the current C-compiled `bin/mhs` (`7720fa83`) alongside estimates for hand-written ARM64 `evala` and its assembly-ABI helpers:

| Component | Current C `bin/mhs` (ARM64) | Estimated `evala` (ARM64) | Notes |
|---|---:|---:|---|
| **C wrapper + prologue / epilogue** | ~42 insns (168 B) | ~30 insns (120 B) | C-ABI `evali()` wrapper (~25 insns) + 2–4 insn `evala` entry/return |
| **Unwind loop, slice check, & main dispatch** | ~45 insns (180 B) | ~25–35 insns (100–140 B) | `tbz`/`tbnz` spine loop, `D_IND` chase, `br` dispatch |
| **Combinators** (`S..C'B`, `IO.*`, `seq`, `default`) | ~385 insns (1,540 B) | ~250–320 insns (1.0–1.3 KB) | ~10–18 insns each; ~90 insns in C are rare partial-arity `COUNT(red_*)` branches |
| **Case & constructors** (`V_CASED`, `V_CASES`, `V_CONSTR`) | ~160 insns (640 B) | ~90–120 insns (360–480 B) | `V_CONSTR` shrinks to plain `ret`; `V_LOOKD`/`V_LOOKS` removed; keeps `nn == 0/1/2` fast paths & sparse binary search |
| **Int binops (30) & unops (6)** + `ret:` | ~250 insns (1,000 B) | ~120–160 insns (480–640 B) | Eliminates `T_BININT1/2`, `T_UNINT1`, and secondary op switch; shared `eval_binint` helper (~25 insns) + 3–5 insns/op |
| **Cold alloc / error / C-transition stubs** | ~136 insns (544 B) | ~40–60 insns (160–240 B) | 17 C-ABI `ev_alloc*` stubs collapse to 1-insn `bl allocN_slow` + one shared C-call trampoline |
| **Subtotal: core evaluator** | **1,018 insns (~4.1 KB)** | **~560–720 insns (~2.2–2.9 KB)** | Fits comfortably inside a single 4 KB page |
| **`bump_refill` + alloc slow paths** | 640 insns (2,560 B) | ~60–90 insns (240–360 B) | C inlines `bump_refill_body()` 3× across `_ev_alloc1/2` + `_bump_refill`; asm shares one ~45-insn `bump_refill` |
| **Dispatch jump table(s)** | 224 B | 164 B – 2.6 KB | 16-bit offsets (~164 B), 8-byte pointers (~656 B), or 32-byte fixed-stride inline slots (~2.6 KB, absorbing small combinator bodies) |
| **Total (code + tables)** | **~1,660 insns (~6.9 KB)** | **~620–810 insns (~2.7–3.8 KB)** | ~½ the footprint of the C-compiled code (~700–900 lines of asm per arch) |

- **Per-combinator tail dispatch** (if adopted after benchmarking §5) adds roughly 6–8 instructions per hot combinator (~50–80 insns / ~200–320 B for the top 8–10 combinators).
- **x86-64:** Comparable instruction count (~650–850 insns; memory-operand instructions save a few insns while any spilled globals add a few) and similar code footprint (~2.5–3.5 KB at ~3.5–4.5 bytes/insn).

---

## 9. Maintainability & Verification

- **Source format (`.S` with `cpp` + `.macro`):** Write the assembly in uppercase `.S` files so `cc` runs `cpp` automatically:
  - Use `cpp` for `#include`ing shared constants/offsets, register aliases (`#define rn x0`, …), and the small Mach-O (`__APPLE__`) vs. ELF symbol/section wrapper at the top of the file.
  - Use the assembler's `.macro`/`.endm` (portable across Clang's integrated assembler and GNU `as`) for zero-cost multi-line abstractions (`CHECK`, `ALLOC1`/`ALLOC2`, `GOIND`, `GOAP`, `GOAP2`, `DISPATCH`, `CALL_C`).
- **C/Assembly layout sync:** Generate an assembly include file (or build-time `static_assert`/check program) from C for `enum node_tag` values, `MK_*` tag bitmasks, and `struct node` / RTS offsets so C and assembly cannot drift silently.
- **Differential testing:** Gate `evala` behind a compile-time switch (e.g. `-DASM_EVAL=1`), run the full test suite against both C `evali()` and `evala`, and verify bit-for-bit identical `.comb` output on compiler self-compilation.
