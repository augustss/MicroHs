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
- **Assembly → C (`EV_SAVE` / `EV_LOAD`):** Before calling any C function (`slice_end`, `gc_for`, `evalprimop`, `raise_rts_exn`, `stackerr`, `mhs_err`), `EV_SAVE` flushes `rstack_ptr`, `rglob_slice`, `rbump_ptr`, and `rbump_end` to C globals, and `EV_LOAD` reloads them on return. This is **required for `longjmp` safety**: `yield()` (`resched()`) and exceptions (`raise_exn()`) may `longjmp` out of C without returning to `L_evala`.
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
- **TODO: all arithmetic in assembly.** The `Int64`/`Word64`, `Float`, and `Double` operators are among the other tags: `evalprimop` evaluates their arguments with recursive `evali` calls, and `evalprimret` does the operation, after reading the operator back from the stack entry (`p = FUN(TOP(1))`). Until they are in assembly, nothing may change the `FUN` field of a node that is on the stack of an evaluation in progress without taking this into account; see the JIT in section 10.

---

## 4. GC, Stack Discipline, & Concurrency

- **Non-destructive GC:**
  - Raw unboxed `Int` values (`L_eval_binint`) are extracted immediately after the first `bl L_evala` and kept on `[sp]` across the second `bl L_evala`.
  - Boxed `NODEPTR`s (`L_eval_binbs`, `V_CASED`, `V_CASES`, combinators) stay rooted on `rstack_ptr`, and the redex `n` is reloaded from `rstack_ptr` after any recursive `bl L_evala`.
- **C stack depth:** Each recursive `bl L_evala` uses 16 bytes on `[sp]`, well within OS stack limits for MicroHs self-compilation (~1,800 depth).
- **Slices & sampling:** `L_evala_top` counts `rglob_slice` down, and `L_evala_yield` calls `slice_end(n)` in C when it reaches 0. Without sampling that is the end of the thread's time slice (`yield()`). With `+RTS -S` the count down is a sample interval instead: `slice_end` takes a sample of the node being evaluated (`sample_node`), and yields when a time slice worth of intervals has passed. So the sampler costs nothing per reduction, and needs no register.
- **Threads & exceptions:** `EV_SAVE` / `EV_LOAD` around every C call ensures `resched()` (from `yield()`, which `slice_end()` calls) and `raise_exn()` (`longjmp`) work transparently across deep `L_evala` call chains.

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
  - `D_JIT` (`TAG_D_JIT`, `uarg.uujit`) points to a writable C-heap `struct jit_desc` (`jd_code`, `jd_size`, `jd_next`, `jd_marked`, `jd_arity`, `jd_nrefs`, `jd_orig`, `jd_refs[]`, with `ASM_JIT_DESC_REFS = 48`) tracked on `all_jits` and `munmap`ped during GC sweep.
  - Code is mapped per function with `mmap(..., PROT_READ | PROT_WRITE, MAP_PRIVATE | MAP_ANON | MAP_JIT)` + `sys_icache_invalidate` + `mprotect(..., PROT_READ | PROT_EXEC)` (W^X).
  - `evala_jit_helpers` in `.data` exports `L_evala`, `L_evala_top`, `L_evala_ret`, `L_evala_gobool`, `L_evala_yield`, `L_bump_refill_asm`, `L_alloc1_slow`, `L_jit_yield`, `L_evala_stackerr`, `L_evala_raise_div0`, and `L_evala_raise_ovf` via `IO.jithelpers`; `IO.numtags` exposes `T_LAST_TAG` for building the primop tag table via `Mhs.Extract.tagName`; `IO.mkjit` constructs `D_JIT` nodes (taking `Maybe a` for `jd_orig`). `Mhs.Compile` exports `compileIO :: a -> IO a`, `compile :: a -> a` (`unsafePerformIO . compileIO`), `compileDiag :: a -> IO a`, and `compileAfter :: Int -> (a -> b) -> (a -> b)` (which runs the original function for `n` calls before JIT-compiling once via an `IORef`, falling back to `f` when `IO.jithelpers == nullPtr`).
  - **Initial combinator-style codegen baseline (`Mhs.Compile`):** Compiles reflected `Lam`/`Case`/`App`/`Con`/`Lit` graphs without unboxing or batched allocation (allocating each `AP` via `ALLOC1` and using `rstack_ptr` for intermediate GC safety):
    - `nfib 36`: `951 ms → 577 ms` (**1.65x faster**, `-39.3%` CPU time, `getCPUTime`).
    - `sumTree (mkTree 22)`: `180 ms → 117 ms` (**1.54x faster**, `-35.0%` CPU time, `getCPUTime`).
- **Current `Mhs.Compile` + `Mhs.Extract` pipeline (implemented on `asm-eval`):**
  - **Graph extraction (`Mhs.Extract`) instead of `Mhs.Reflect.reflect`:** `compileWith` uses `extract 4000` + `extractionProg` + `decompile` rather than `writeSerializedBS`/`reflect`. `extract` copies partial-application code nodes up to the limit and stops at `Redex` (automatically leaving cold `T_RAISE`/`error`/`undefined` arms uncompiled), non-literal `Whnf`s, `Cycle`s, and `Depth` cuts, returning their original `Ptr Cell`s in `refs`. `IO.ptrtonode` (`T_IO_PTRTONODE`) turns those `Ptr Cell`s into `RefVal`s pointing at the original heap `NODEPTR`s (with `nodeAddr x \`seq\` return res` keeping `x` alive until `jd_refs` are populated).
  - **Runtime & sharing fixes:** `IO.mkjitstub` / `IO.setjitref` support mutually recursive `Prog defs` via GC-safe `D_JIT` stubs (since `D_IND` is short-circuited/freed by `mark()`); `IO.ffinode` (`T_IO_FFINODE`) materializes `Lit (LFFI name)` references (`D_IO_CCALL`/`D_BADDYN`); `Mhs.Reflect.decompile` preserves sharing with `Let1` for non-atomic duplicated arguments of `S`/`S'`; `Mhs.Extract.select` binds `!newIndex` strictly so it is not recomputed per entry.
  - **Implemented codegen optimizations:**
    - Evaluatedness tracking (`Param`/`Slot`/`DirectSlot`) and unboxed `Int`/`Word`/`Char` arithmetic, bitwise (`and`, `or`, `xor`, `inv`), shifts (`shl`, `shr`, `ashr`), unary ops (`neg`, `uneg`, `inv`), and inline `Case` comparisons (`<`, `<=`, `>`, `>=`, `==`, `/=`, `u<`, `u<=`, `u>`, `u>=`).
    - The same for `Int64`/`Word64` (`I+`, ..., `Iu<`, ..., computed like `Int`, but boxed as `D_INT64`), and for `Double` and `Float` (`d+`, `d-`, `d*`, `d/`, `dneg`, `d<` .. `d/=`, and the `f` versions). The primitive tables `arith2`, `arith1`, and `compareOp` give each primitive its type (`UTy`: `UInt`, `UInt64`, `UDouble`, `UFloat`). An unboxed value is always in an X register (a `Double` as its bits, a `Float` in the low half), so the operand code is shared, and the floating point ops `fmov` through `d0`/`d1` (`s0`/`s1`). The result is boxed with the type's value tag (`D_INT` is in `x27`; `D_INT64`, `D_DBL`, and `D_FLT32` are loaded into `x10`). `fcmp` comparisons use `mi` for `<` and `ls` for `<=`, since `lt` and `le` are true for a NaN, so all comparisons except `/=` are false for a NaN, as in the C runtime. `quot` and `rem` (`quot`, `rem`, `uquot`, `urem`, and the `I` versions) use `sdiv`/`udiv` (and `msub`), and branch to cold stubs that jump to `L_evala_raise_div0` for a 0 divisor, and to `L_evala_raise_ovf` for `minBound` `quot` `-1`; `rem` by `-1` gives 0 without a test. Since they can raise an exception they are only computed when the value is needed (`arithOp2`), never speculatively (`isStrictSafe` only allows `arith2`). The conversions are unary primitives in `arith1`, with the type of the result (the operand code does not depend on its type): `itod`/`itof`/`Itod`/`Itof` use `scvtf`, `utod`/`utof` `ucvtf`, `dtoi`/`ftoi` `fcvtzs`, and `dtof`/`ftod` `fcvt`, which is what the C casts in the runtime compile to, so out of range values and NaN give the same results; `itoI`, `Itoi`, `utoU`, and `Utou` need no code, only the other tag. The raw bit casts `toDbl`, `fromDbl`, and `toFlt` need no code either; `fromFlt` zero extends with `mov w0, w0`, since the upper half of an unboxed `Float` is undefined (the runtime only sets the low half of a `D_FLT32` payload).
    - Batched `ALLOC_BLOCK` (single `rbump_end - rbump_ptr >= k * 16` check) with out-of-line `SLOW_BLOCK` `ALLOC1` fallback.
    - Lambda-lifting (`liftBody`) of inner `Lam`, non-tail `Case`/`Let1`, and recursive `Let` bindings into helper `D_JIT` nodes.
    - Special-cased `seq` (`evalSeqArg`) and bottom-up `Let1` strictness (`isStrictIn` + `unboxedTy` -> `LET1_STRICT_INT` (or `_DBL`, `_FLT`) direct unboxed compute + value node box).
    - Direct self-tail-call loops (`SELF_LOOP_PROLOGUE` + `SELF_TAIL_CALL` -> `b lLoop`, with `cgSelfSlot` tracking `self`), avoiding `AP` allocation and `L_evala_top` dispatch on saturated tail self-calls. Each `lLoop` entry decrements `rglob_slice_w` (`w22`) and branches to a cold `lYield` stub (`L_jit_yield`: `EV_SAVE; bl slice_end; EV_LOAD; ret`) when `<= 0` so tight native loops remain preemptible.
    - Pointer stack overflow check: JIT code pushes on `rstack_ptr` without checking `rstack_limit` per push. Instead the code generator records the deepest stack it can reach (`cgMaxPush`, words below `rstack_ptr` at entry, including `case` fields and the self loop prologue), and every JIT function starts with `CHECK_STACK n` (`sub x8, rstack_ptr, #8n; cmp x8, rstack_limit; b.lo`) branching to `L_evala_stackerr`. This gives the same guarantee as `L_evala`'s check before each push.
  - **Measured benchmarks (warmed up, Apple Silicon, `+RTS -H80M -RTS`):**
    - `Mhs.WordMap.insert` (`100k`): `16 ms` compile, `392 ms → 94 ms` (**4.17x**).
    - `Mhs.WordMap.lookup` (`1M`): `4 ms` compile, `1,098 ms → 255 ms` (**4.31x**).
    - `MicroHs.IdentMap.insert` (`100k`): `54 ms` compile, `792 ms → 100 ms` (**7.92x**).
    - `MicroHs.IdentMap.lookup` (`1M`): `2 ms` compile, `1,340 ms → 412 ms` (**3.25x**).
    - `nfib 32` (`Int`): `2 ms` compile, `185 ms → 32 ms` (**5.78x**); `nfibLet 32`: `2 ms` compile, `146 ms → 27 ms` (**5.41x**).
    - `nfibI 28` (`Integer`): `12 ms` compile, `449 ms → 533 ms` (**0.84x**).
- **The same compiler in C, in the runtime (`src/runtime/jit.c`, `src/runtime/jit_arm64.c`, `Mhs.CompileC`):**
  - **What it is:** `Mhs.Compile` in C, with the parts of `Mhs.Extract` (`extract.c`) and `Mhs.Reflect` (the decompiler) that it uses. `jit.c` is included by `eval.c` when `WANT_JIT` is set, which it is when `HAS_ASM` is. The primitive `compile` (`T_COMPILE`) evaluates its argument and compiles it (`jit_compile` in `evalprimop`), and `Mhs.CompileC` exports it as `compile :: a -> a` and `compileIO :: a -> IO a`. It gives the argument back if it is not a function (a partial application with parameters left), if it cannot be compiled, and in a runtime without the JIT (where `compile` is the identity), so a program that uses it runs everywhere. `Mhs.Compile` is still there, and the two do not use each other.
  - **Steps:** extract (`jx_extract`, limit 4000) → combinator expressions with the large shared nodes as definitions (`jc_prog`) → lambda expressions by symbolic reduction (`jc_dec`) → the commuting conversion (`jc_cc`) → lambda lifting, so that a `case`, a `let`, or a lambda is only in tail position (`jc_lift_tail`) → blocks (`jc_tail` etc) → instructions (`jc_expand`) → machine code (`ja_assemble` in `jit_arm64.c`) → a `D_JIT` node (`new_jit_raw`).
  - **Blocks and instructions:** the code generator makes blocks, the "little assembly" operations of `Mhs.Compile`: an operation with operands, e.g., `CHECK_ARITY 1 L0`, `ALLOC_BLOCK 2 L2`, `EVAL_UNBOX_ARG x1`, `OVERWRITE_REDEX (pop=6)` (the list is `JC_BLOCKS`). A machine independent pass expands each block into instructions (`struct jc_insn`, `enum jc_iop`) for an abstract machine with the registers of the evaluator (`JR_STK`, `JR_BUMP`, …, three result/argument registers and four temporaries) and a load/store instruction set. The backend only knows the instructions: it has the register numbers, the condition codes, the encodings, the constant loading (`movz`/`movn`/`movk`, or the literal pool for more than two instructions), and the mnemonics for the listing. So a second backend is the size of `jit_arm64.c` (430 lines), and a block can later be made an instruction of its own for a backend that can do it better than the expansion.
  - **No garbage collection during a compilation:** the extracted code has pointers into the graph, and the collector removes indirections and reduces. So a compilation evaluates nothing, and allocates at most `JC_MAX_NODES` (16384) nodes: the `D_JIT` nodes, and the graphs of the lifted functions (see below; the most that a function of 4000 application nodes needed in a compile of the compiler is 4414); `T_COMPILE` collects first if there are fewer free, and does not compile if there still are. All other memory is from an arena that is freed after the compilation, and a failure (`jc_fail`, e.g., a branch out of range) is a `longjmp` back to `jit_compile`, which then returns its argument.
  - **`+RTS -dj`:** prints to `stderr`, for each compilation, `=== JIT decompiled ===` and the lambda expression that the decompiler gives for the whole function (with the shared definitions, `_N = ...`), as it is before the lambda lifting. If the commuting conversion changes it, `=== JIT converted ===` and the expression after the conversion follow. Then each function that is compiled: a header (`=== JIT name arity=A ninsns=N nrefs=R ===`), the lambda expression, and then each block as a comment line (`; ALLOC_BLOCK 2 L2`) followed by its instructions with offset, encoding, and ARM64 mnemonics (`  0040: cb170308    sub x8, x24, x23`), and the literal pool last. A constant that is the address of a helper has the name of the helper as a comment (`ldr x2, =0x104f90fc0 ; L_evala`). A compilation that fails prints `JIT: cannot compile: why`.
  - **Checked against `Mhs.Compile`:** the labels and the variables are numbered in the same order, so the machine code is the same, instruction for instruction. A program that compiles each function with both, `Mhs.Compile.compileDiag f` (to `stdout`) and `Mhs.CompileC.compile f` with `+RTS -dj` (to `stderr`), and a `diff` of the code lines of the two, shows no difference for the 39 functions of `tests/JitCompile.hs` (86 compiled functions, 10112 lines) and for 34 functions of the compiler and the libraries (`typeCheck`, `desugar`, `compileOpt`, `lex`, `parseDie`, `sortBy`, `show`, `readMaybe`, …: 319 compiled functions, 82275 lines). That was the state then. `Mhs.Compile` is frozen, and the compiler in C has changed since: e.g., the second argument of a `seq` stays in tail position, there is the commuting conversion, and a small shared node is not a definition.
  - **Compile time (2026-12-07, Apple Silicon, `+RTS -H80M`, `benchmarks/jit.sh`):** the C compiler takes a few tenths of a millisecond for a function, where `Mhs.Compile` takes 3–50 ms. Times in ms: the first compilation of the function in the process, and the average of the following ones (200 for C, 20 for Haskell); the instructions are per compilation, from `/usr/bin/time -l`. The first compilation is the one that counts, since a function is compiled once; it is 3–13 times slower than a repeated one also when another function has been compiled before, so it is not a start up cost of the process (not investigated; probably the graph of the function is cold in the cache). The machine code, and so the run time, is the same for both compilers.

    | Function | Code | `Mhs.Compile` first | repeated | instructions | `jit.c` first | repeated | instructions |
    |---|---|---|---|---|---|---|---|
    | `Mhs.WordMap.insert` | 6 functions, 1516 insns | 12.3 | 14.0 | 185M | 0.26 | 0.028 | 0.48M |
    | `Mhs.WordMap.lookup` | 1 function, 214 insns | 3.9 | 3.1 | 56M | 0.14 | 0.005 | 0.09M |
    | `MicroHs.IdentMap.insert` | 9 functions, 4344 insns | 52.7 | 60.2 | 726M | 0.44 | 0.077 | 1.47M |
    | `MicroHs.IdentMap.lookup` | 4 functions, 408 insns | 3.2 | 2.7 | 49M | 0.14 | 0.008 | 0.14M |

    The run times of the same benchmark, interpreted → compiled: `WordMap.insert` (100k) `291 ms → 47 ms` (**6.2x**), `WordMap.lookup` (1M) `1,391 ms → 406 ms` (**3.4x**), `IdentMap.insert` (100k) `898 ms → 155 ms` (**5.8x**), `IdentMap.lookup` (1M) `1,887 ms → 918 ms` (**2.1x**). They are not comparable with the numbers under "Measured benchmarks" above, which are from another program (not in the repository) with another workload; its compile times for `Mhs.Compile` were the same (16, 4, 54, and 2 ms).
  - **Warm up before compiling:** only what has been evaluated is code, so a function must have been used on all its normal paths before it is compiled. In the benchmark, `Mhs.WordMap.insert` compiled before its first use is a wrapper of 160 instructions around a redex. (And `primRnfNoErr` does not count as a use: it silently gives up where the evaluation calls C, as the `Integer` literals of `Mhs.WordMap` do.)
  - **Differences from `Mhs.Compile`:** a literal is a reference to its node in the graph, not a new node; a `ByteString` is a reference like any other value in WHNF, and there is no rule for `fromUTF8` of a literal (neither showed up in the comparison); a function that cannot be compiled is returned as it is, where `Mhs.Compile` calls `error`.
  - **A bug found on the way, fixed in both:** a definition (a shared node) of the function can use the function itself, e.g., in `MicroHs.Lex.lex`; the function then needs a stub too, like the definitions, or it is an unbound variable in the definition.
  - **Kept as it is:** each use of a reference gets its own entry in `jd_refs`.
  - **Code memory:** the code is copied into chunks of executable memory (`JIT_CHUNK`, 1 MB), each filled from the front (`jit_code_alloc_copy`); a function used to get an `mmap`ed page of its own, 16 KB for 0.6 KB of code on average. On macOS a chunk is `MAP_JIT` memory, made writable for the copy with `pthread_jit_write_protect_np`; elsewhere the chunk is `mprotect`ed for the copy (not tested). The GC frees the code with the descriptor, and the memory is used again when a whole chunk is free: the code of functions that stay is packed, and what a benchmark of the compiler makes is given back. The `jit.c` columns of the table above are with this; a repeated compilation took 0.041, 0.009, 0.097, and 0.017 ms with a page per function.
  - **Test:** `tests/JitCompileC.hs`, which is `tests/JitCompile.hs` for `Mhs.CompileC`, with the same output in a runtime without the JIT.
- **The JIT, `+RTS -j[N[,T]]` (2026-12-07):** the sampler gives each node that gets hot to the compiler (`sample_hot` → `jit_hot` in `eval.c`). Off by default. `-j` is `-j1000,20`: a sample about every 1000 reductions, and a node is hot after 20 samples. The threshold was 100 until the measurements under "Interval and threshold" below, so most of the numbers here are for `-j1000,100`.
  - **Install:** the hot node (an application, i.e., a function value) is overwritten with an indirection to the `D_JIT` node, so every pointer to it reaches the code. The node can be on the stack as a part of a spine that is being unwound, typically below the evaluation of the scrutinee of its own `case`, and its argument is fetched from it later. So if it is on the stack, the running thread is rescheduled (`must_resched`, which makes `yield` reschedule also when there is no other thread): the stack is dropped, and built again from the graph when the thread runs. Nothing else keeps a function node over an evaluation and looks into it afterwards: the assembly evaluator and the compiled code have their nodes on the stack, and `rnf_rec` saves the argument first.
  - **No reschedule while a compiled function is on the stack:** the interpreter loses nothing by a reschedule, but a compiled function that is on the stack starts again from its entry, and what it has done is lost: the iterations of a loop, and the evaluation so far of a thunk that it built. So a node that is on the stack is not compiled while a compiled function is there too (each has its `D_JIT` node on the stack); it is tried again after `JIT_WAIT` (50) more samples. Measured on a compile of the compiler (with `-j1000,100`, before the look-through below):

    | What is done with a hot node | Instructions | Nodes compiled | Reschedules |
    |---|---|---|---|
    | compile, and always reschedule (the first version) | 490G | 1559 | 1559 |
    | compile, and reschedule if it is on the stack | 113.5G | 828 | 22 |
    | wait if it is on the stack | 120.2G | 865 | 0 |
    | wait if it and a compiled function are on the stack, reschedule if only it is (what is done now) | 114.2G | 830 | 2 |

    The interpreter needs 154.6G. The second and the last row are the same within the noise: one more character in the command line moves the nodes, and with them the sampler's hash table, which changes the count by 1–2%. The first version took 3 times as long as the interpreter.

    The lost work is not just time. The work that is done again can make a new node that gets hot while it is on the stack, which reschedules again, and so on: with a threshold of 1 (`-j2,1`) the compiler never finished compiling a small program, with the same stack at reschedule after reschedule. (With what it does now that setting is only slow: nearly every node gets hot, and each try looks through the stack.)
  - **No GC in `jit_hot`:** it runs in `slice_end`, at the start of an evaluation, where the node to evaluate is not a root. When there are fewer than `JC_MAX_NODES` free cells the compilation is put off to the node's next sample.
  - **What is not compiled:** the permanent nodes of the runtime (`combPFst` etc.): the GC does not look at them, so they cannot point to the heap (`U K` was the 32nd hot node of the compiler, and its code was freed); a hot node that is data, or a partial application of compiled code ("not a function" in the report); and a function with a tick, since the code does not count it (`compile` still compiles those).
  - **Serialization:** `jd_orig` of the descriptor is a copy of the node as it was, so the code is written as `compile` applied to the original graph. In the original graph a recursive call is a pointer to the node, which now is the code, so after a load the function is compiled again with its recursive calls through the evaluator.
  - **Every compiled function has a graph** (`jd_orig`), since that is what is serialized, and a closure of any of them can be in a value. `mhs -CW` with `-j` used to fail with the exception `Serialize` (`serialize JIT unimplemented`), since the cache of the compiler has such closures. A compilation makes four kinds of code:
    - The function itself: its graph is the node it was extracted from (with `-j` the copy of it).
    - A definition, i.e., a shared node of the function, which is compiled as a function of its own: its graph is that node.
    - A stub, which is code without parameters that enters a definition, for the uses of it before it is compiled: its original is the code of the definition, and it is serialized as that code.
    - A function that the lambda lifting makes (a lambda, a `case` or `let` that is not in tail position, a local recursive function). No node of the graph is that function: it is cut out of the lambda expression, and a graph has no variables. Its graph is made by bracket abstraction in C (`jc_graph` in `jit.c`), from the lambda expression that its code is generated from, the one `-dj` prints: a `case` is its combinator applied to the arms, `let v = a in b` is `(\ v -> b) a`, and a function that uses itself is `Y`. The rules are those of `MicroHs.Abstract` for `K`, `I`, `B`, `C`, `S'`, and `C'`; the other combinators only matter when the evaluator runs the graph, which it does not do where `compile` works. The graph refers to the code of the functions that were lifted out of the function, as the code does.

    Read back and compiled, such a graph gives the lambda expression it was made from (see the listing of `tests/JitCompileC.hs` with `-dj`). The exception is a local loop: `compile` evaluates `Y f` to a partial application with a redex in it, and the code calls the evaluator for that in every iteration.

    Numbers for a compile of the compiler (2026-12-07): the graphs are 0.7 to 0.9 nodes for each application node of the extracted code (27798 for 41192 with `-j1000,100`, 248798 for 326564 with `-j1000,2`), and making them adds up to a fifth to the compile time (0.026 s, and 0.029 s before, with `-j1000,100`; 0.106 s and 0.096 s with `-j1000,20`; 0.153 s and 0.126 s with `-j1000,2`; the nodes that are compiled are not the same ones). The run takes the same number of instructions as before, as the mean of four runs with the nodes at other addresses (a longer name of the binary): 83.5G and 83.3G before with `-j1000,100`, 67.0G and 67.0G with `-j1000,20`, 60.4G and 60.7G with `-j1000,2`. The cache that `mhs -CW` writes with `-j1000,100` and with `-j1000,2` is read by `mhs -CR` with and without `-j`, and the output is the same.

    The extraction looks through a lifted function as through any code. A closure of one with free variables stays a value: it is a partial application of code that has enough arguments for the head of the graph. Code without parameters, i.e., a stub, is a redex, as it was, and is not looked through.

    What was tried and is not in the tree:
    - The graph of the expression as it is before the lifting, so no graph refers to code: 2.4 graph nodes for each application node (18779 for one function), since what is nested is abstracted once for each level, and three times the compile time at a threshold of 2 (0.12 s to 0.35 s).
    - A cycle in place of `Y`, as `Y` makes it when it is run: read back, a loop is then compiled without a redex. But with `-j1000,2` 5 of 8 runs took 63G to 64G instructions and 3 took 60.5G; with `Y` it is 1 of 8, and before the graphs 1 of 4.
    - Looking through stubs: 3 of 3 runs with `-j1000,2` took 63.7G.

    So with a threshold of 2 a compile of the compiler takes either 60G or 64G instructions (8% more reductions in the evaluator), and what the extraction looks through changes how often. Why is not known. With a threshold of 20 or 100 there is no such difference.
  - **Repeatable:** the sampler's table is hashed on the index of a node, not its address, so every run compiles the same nodes at the same points. (But one more character in the command line moves the nodes, and then other nodes are compiled.)
  - **The sample interval varies** (`sample_next`): the interval, give or take a quarter of it, from a fixed pseudo-random sequence. With a fixed interval the samples can be in step with a loop. The loop of `benchmarks/Loads/NumericIntegration.hs` takes 75 reductions, so an interval of 1000 only ever saw 3 points of it: 3 small pieces were compiled, the loop never was, and the program took 2.6 s instead of the interpreter's 1.4 s. Now it takes 0.9 s.
  - **Compiled code is looked through** (`extract.c`): where the extraction of a function finds a `D_JIT` node, it goes on in the graph that the code was compiled from (`jd_orig`), so the function gets the code of what it uses in it, also of what was compiled before it. Before this, compiled code was a value to the extractor, and the function called it through the evaluator. That was what kept most of the time in the evaluator, and not the size limit. For the compile of the compiler with `-j1000,100`, before the change:

    | What happened to the 1011 hot nodes | Nodes |
    |---|---|
    | compiled | 805 |
    | not a function: a partial application of compiled code | 143 |
    | not a function: a constructor with fields | 54 |
    | nothing to compile: a partial application of a primitive (`IO.>>=`, `+`, ...) | 7 |
    | a permanent node of the runtime | 2 |

    | Where the extraction stopped | Places before | Nodes before | Places now | Nodes now |
    |---|---|---|---|---|
    | compiled code: the code, or a partial application or a call of it | 1209 | 442 | 229 | 71 |
    | compiled code that starts a cycle | | | 131 | 50 |
    | a constructor with fields | 312 | 53 | 464 | 104 |
    | a constant (`INT`, `INT64`, `FORPTR`) | 183 | 56 | 540 | 112 |
    | a redex of a combinator or a primitive | 467 | 69 | 950 | 144 |
    | the start of a cycle, not compiled | 166 | 26 | 207 | 35 |
    | the size limit, 4000 application nodes | 215 | 2 | 161 | 2 |
    | the exploration limit, 16000 nodes visited | 30 | 3 | 98 | 10 |
    | all | 2582 | | 2780 | |

    ("Before" is for the 805 compiled nodes, "now" for the 798 that are compiled after the change, of 954 hot ones.) Before, more than half of the compiled nodes had 1 or 2 application nodes (351 and 177 of the 805; 247 of those were just a use of compiled code), and 442 of them stopped at compiled code. A function was compiled in pieces: whichever partial application inside it had its 100 samples first was compiled by itself, and then everything that contained it called it. Now the code of a hot node has 52 application nodes on average, before it had 25. The redexes are now mostly `U` (416), `B` (239), `C'B` (115) and `fromUTF8` (61): what had not been evaluated when the function was compiled.

    A node that is found through compiled code but is not copied, since it starts a cycle or is cut, is a reference to the compiled code. A partial application of compiled code that is saturated for the head of the original (code with 3 parameters for `B + ...`) stays a value. A function that the lambda lifter made had no original then, and was a value; now it has one (see "Every compiled function has a graph"). The root is not looked through, so a hot partial application of compiled code is still "not a function" (94 nodes now). `Mhs.Extract` does not do this.
  - **Self-compile** (Apple Silicon, `MicroHs.Main` with the libraries, no cache, `/usr/bin/time -l`; the output is identical):

    | | Time | Instructions | Cycles |
    |---|---|---|---|
    | interpreted | 12.2 s | 154.6G | 55.9G |
    | `+RTS -j1000,100` | 6.3 s | 80.5G | 28.8G |
    | `+RTS -j` | 4.7 s | 60.8G | 21.3G |

    (Before the look-through `-j1000,100` took 112.1G instructions and 38.8G cycles: 8.3 s, when the interpreted run took 11.6 s.) With `-j1000,100` 951 nodes get hot. 815 are compiled, to 2871 functions with 2.00 MB of code, in 29 ms; 136 are not, all but 2 because they are not functions. With `-j` 2785 nodes get hot. 1866 are compiled, to 9222 functions with 6.92 MB of code, in 100 ms; 919 are not, all but 2 because they are not functions. (These are with the small shared nodes inlined, see below; before that `-j1000,100` took 6.5 s and 83.1G instructions, and `-j` 5.1 s and 65.4G, with 3492 and 11277 functions.) Without the install (the code thrown away) 2855 nodes get hot and compile to 19087 functions with 11 MB of code: when a function is code, the nodes inside it no longer show up in the samples.

    Where the time goes with `-j1000,100` (the `sample` tool, 1 ms samples of the whole run, by the function that is running): 14% in compiled code, 75% in the evaluator, 9% in the GC, 2% in the system. That is 0.9 s, 4.8 s and 0.6 s of the 6.5 s. Interpreted, with `-S`, it is 12.1 s, of which 1.4 s in the GC. The evaluator does 1.41G reductions with `-j1000,100`, 1.09G with `-j`, and 2.63G without. In 13% of the sampler's samples the evaluator is at a call of a compiled function (the `JIT` head in the `-S` report; 31% before the look-through).

    What the evaluator does with `-j` (the default, `-j1000,20`). Each sample is one pass of the evaluator's loop (`L_evala_top`): the start of an evaluation, or the next reduction of one. A scratch build sorted the samples by what the node with its arguments is, a value or a redex and with what head, and by who asked for the evaluation (the return address of `L_evala`: in compiled code or not):

    | Passes of the evaluator's loop | Interpreted | `-j` |
    |---|---|---|
    | an evaluation of what is a value already | 0.28G | 0.49G |
    | a call of compiled code | | 0.33G |
    | a reduction of a combinator or a primitive | 2.35G | 0.28G |
    | all | 2.63G | 1.09G |

    So 12% of the interpreter's reductions are left, and they are a quarter of what the evaluator does. The other three quarters are evaluations of values and calls of compiled code. Compiled code asks for 85% of it all:

    | Asked for by | What | Share | The heads |
    |---|---|---|---|
    | compiled code | a value | 40.9% | a constructor 29.7%, compiled code (a function value) 7.1%, an `Int` 4.0% |
    | compiled code | a call of compiled code | 28.0% | |
    | compiled code | a combinator or primitive redex | 16.2% | `B` 3.0%, `C'` 2.1%, `S'` 1.3%, `bs==` 1.2%, `C` 1.1%, `S` 1.0%, a `case` 1.0% |
    | the runtime | a value | 3.7% | |
    | the runtime | a call of compiled code | 2.2% | |
    | the runtime | a combinator or primitive redex | 9.0% | `B` 1.9%, `C'` 1.2%, `C` 0.7%, a `case` 0.7%, `S'` 0.7% |

    Compiled code calls the evaluator for every evaluation, also of an evaluated `Int` or constructor (for a constructor the evaluator's unwinding is what puts the fields on the stack for the `case`), and a lazy expression in compiled code is an application of a lifted function, so its evaluation is a call of compiled code through the evaluator. Of the calls of compiled code, 18.5% (of all samples) are on new application nodes only, i.e., such thunks or calls built at run time, 4.7% have a shared node on the spine, and 7.0% have at most one application node (a stub, or a function of one argument). Of the combinator reductions that are left, about half have a shared node on the spine and half only new nodes. 21.2% of the samples have a recurring candidate: 5.2% one that got hot and was not compiled (nearly always since it is not a function), 16.0% one that is not hot yet. This counts passes, not time: an evaluation of a value is the cheapest of the three. The time is not split.
  - **Interval and threshold** (the same compile, best of 3; measured before the small shared nodes were inlined, which takes `1000,100` to 80.5G, `1000,20` to 60.8G and `1000,2` to 53.7G and 58.3G on two layouts of the heap):

    | `-j` | Time | Instructions | Nodes compiled | Code |
    |---|---|---|---|---|
    | `1000,100` | 6.48 s | 83.1G | 798 | 2.1 MB |
    | `1000,50` | 5.80 s | 74.7G | 1300 | 4.7 MB |
    | `1000,20` (the default now) | 5.09 s | 65.5G | 1844 | 7.4 MB |
    | `1000,10` | 5.10 s | 66.6G | 2394 | 11.9 MB |
    | `1000,5` | 4.84 s | 63.7G | 2709 | 15.5 MB |
    | `1000,2` | 4.47 s | 59.4G | 2844 | 14.2 MB |
    | `300,30` | 5.13 s | 65.6G | 2554 | 10.6 MB |
    | `100,20` | 5.21 s | 66.0G | 3196 | 17.8 MB |
    | `3000,30` | 6.24 s | 81.1G | 863 | 2.5 MB |

    A lower threshold is better now, down to about 20; below that there is little more, for twice the code. Before the look-through there was no trend (95.9G to 123.4G for the same settings): which node inside a function got hot first decided more than how early or how many. So the default threshold is 20 now; it was 100 for these runs.
  - **The benchmarks of `benchmarks/Loads`** (seconds, best of 3, the same output in every case; "before" is before the look-through):

    | | Interpreted | `-j1000,100`, before | `-j1000,100` | `-j` |
    |---|---|---|---|---|
    | NFib | 0.27 | 0.06 | 0.06 | 0.05 |
    | TightIntLoop | 0.57 | 0.03 | 0.03 | 0.02 |
    | NumericIntegration | 1.43 | 0.93 | 0.82 | 0.82 |
    | FibInteger | 4.45 | 4.19 | 4.15 | 3.19 |
    | FibInt | 0.34 | 0.06 | 0.06 | 0.06 |
    | FibTail | 3.27 | 0.30 | 0.32 | 0.15 |
    | PrimesSieve | 0.23 | 0.20 | 0.20 | 0.20 |
    | MergeSort | 0.60 | 0.29 | 0.22 | 0.12 |
    | ExprEval | 0.22 | 0.09 | 0.08 | 0.07 |
    | ForkJoin | 0.10 | 0.02 | 0.02 | 0.01 |
    | ListFusion | 2.88 | 2.35 | 2.22 | 1.86 |

    The `-j` column is with the small shared nodes inlined (see below; `FibInteger` was 4.15 s, `ListFusion` 2.20 s, `ExprEval` 0.08 s without), and with the second argument of a `seq` in tail position (`jc_lift_tail`). Before that the lifter made a function of it when it was a `case` or a `let`, as of any argument. With a threshold of 20 that made `TightIntLoop` slower than with 100 (1.40G instructions and 0.60G; 4.35G interpreted): another node of the loop gets hot first, `\ acc n -> seq acc (...)`, with the rest of the function in the `seq`, and an iteration was two calls of compiled code through the evaluator, with a thunk for `acc + n`. Now it is a loop in the code: `TightIntLoop` 0.57G instructions (0.06 s before), `FibTail` 3.79G (7.28G, 0.27 s), `ForkJoin` 0.32G (0.73G, 0.03 s). The other eight and the compile of the compiler are as before.
  - **The commuting conversion** (`jc_cc`, on the decompiled expression, before the lifting): a `case`, a `let`, or a `seq` that is the scrutinee of a `case` is not in tail position, so the lifter made a function of it, and the code built a thunk for the call and had the evaluator run it. Now the outer `case` moves into the inner expression, and a `case` of a constructor is the alternative for it:

    | | becomes |
    |---|---|
    | `case (case s of p -> r; ...) of alts` | `case s of p -> case r of alts; ...` |
    | `case (let v = a in b) of alts` | `let v = a in case b of alts` |
    | `case (seq a b) of alts` | `seq a (case b of alts)` |
    | `case C a of ...; C v -> r` | `r` with `a` for `v` if `a` is an atom, and `let v = a in r` if not |

    The first rule has the alternatives once for each arm of the inner `case`, and the last rule then takes one of them where the arm is a constructor. It is used only if that leaves nothing but atoms (a variable, a constant, a reference) in two places: an alternative that is not an atom has to be used by at most one arm (`jc_cc_commutes`, which counts the uses through the `case`s, `let`s, and `seq`s of the arms). `if x > 0 && x < 10 then 1 else 2` is

        case (case > x 0 of { False -> False; True -> < x 10 }) of { False -> 2; True -> 1 }

    which was two functions (86 and 78 instructions), with two application nodes and three passes of the evaluator for a call. Now it is `case > x 0 of { False -> 2; True -> case < x 10 of { False -> 2; True -> 1 } }`: one function of 64 instructions, with two compare-and-branch. `if not (x > y) then a else b` is one comparison for any `a` and `b`, since each is used once. `if x > 0 && y > 0 then x * y else x + y` stays as it was, since `x + y` would be in two places. To share it takes a join point, which the code generator does not have.

    In a compile of the compiler with `-j`, 251 of the 1964 functions that are decompiled change: a `case` moves into 829 `case`s, 150 `let`s, and 1 `seq`, and 989 `case`s of a constructor go away; none is left. 175 `case`s of a `case` stay as they are. In 155 of them it is one alternative that would be in two places, and what would be copied is at most 6 nodes of the expression in 65 of them, 7 to 30 in 53, and more in 57. The compile takes 65.2G to 65.6G instructions (65.8G to 67.0G before; five layouts of the heap each, the same output), with as many code objects and as much code as before, within what the layout changes (11.9 to 13.1 thousand and 7.4 to 8.0 MB; 12.0 to 12.9 thousand and 7.2 to 8.3 MB before). A version that copied every alternative took 65.0G. `ExprEval` takes 1.52G instructions (1.63G; 22 functions, 24 before), and the other ten benchmarks are as before. So this is 1% of the compile: a `case` of a `case` is not where most of the calls through the evaluator come from.
  - **Small shared nodes are not definitions** (`jc_shared`, `JC_INLINE` = 10): a copied node that is used in more than one place was a definition, `_N`: a function of its own with a stub, which the code calls through the evaluator, and which the decompiler cannot see into where it is used. A copied node is a partial application, i.e., a value, so having it in every place that uses it repeats code but no evaluation. Now a shared node of at most 10 application nodes, counting what it uses, is not a definition: it is part of the expression in each place, and the decompiler reduces it there. The expression is at most 21 times the extracted code that way. A node that uses the root, i.e., the function itself, stays a definition: where it is lazy, e.g., the field of a constructor, it would be a lifted function with the function as a parameter, one for each place. `ExprEval` has `\ a b -> self a b (a == 0)` in 6 such places, and took 8% more instructions with it inlined than with this rule.

    What compiled code asks the evaluator for in a compile of the compiler with `-j`, in millions of passes (a scratch build that takes each sample by what the head of the spine is; a call through a stub is two passes, the stub and then the function it forwards to):

    | | Before | After |
    |---|---|---|
    | a value that is not code (a constructor, an `Int`) | 366 | 364 |
    | a combinator or primitive redex | 177 | 176 |
    | a call of a definition, through its stub | 146 | 41 |
    | a call of a compiled hot node | 124 | 125 |
    | a call of a lifted function, i.e., a thunk | 88 | 105 |
    | all passes, with those the runtime asks for | 1070 | 979 |

    There were 2377 definitions in 308 of the 1847 compilations, and there are 699 in 205. The compile takes 60.3G to 61.0G instructions and 4.5 to 4.7 s (65.7G to 66.0G and 5.0 to 5.1 s before; three layouts of the heap each, the same output), with 8.9 to 10.3 thousand code objects and 6.7 to 7.7 MB of code (11.8 to 12.8 thousand and 7.2 to 7.8 MB). `FibInteger` takes 91.8G instructions and 3.19 s (110.7G and 4.15 s), `ListFusion` 52.3G and 1.86 s (58.6G and 2.20 s), `ExprEval` 1.48G (1.52G), and the other eight benchmarks are as before. Other limits, in a scratch build: 40 nodes gave 59.8G and 60.0G with 7.7 and 8.0 MB of code, 1000 nodes 61.0G and 63.4G with 12.2 and 12.6 MB.
  - **Cycles:** the extraction stops at a node that starts a cycle, other than the root, and the code refers to the node. So a function that is made of recursive functions that are evaluated already is compiled to calls of them: with `f = map (+1)` and `g = map (*2)`, `compile (f . g)` is `\ x1 -> cycle_2 (cycle_3 x1)`, and nothing of the two loops is compiled. (With `-j` a loop is compiled when it gets hot itself.) In a compile of the compiler with `-j`, 263 of the 1839 compiled nodes refer to a cycle node (1151 references), and such a node is on the spine in 2.2% of the evaluator's passes. A scratch build that copies the cycles too, as recursive definitions, was worse there: 3% more instructions than without, and 20 MB of code and not 7 MB, since every function then has its own copy of each recursive function that it reaches. For `f . g` it gives two loops, `_2 = \ x1 -> case x1 of { [] -> []; x2 : x3 -> (x2 + 1) : _2 x3 }` and the same for `g`, once the small shared nodes are inlined. So the extraction stays as it is.
  - **A bug in the compiled code, found by `-j`** (fixed, with a test in `tests/JitCompileC.hs`): the code evaluates an argument or a field once, puts the evaluated node in its cell, and later reads the unboxed value through the cell without an evaluation (`UNBOX_EVALED_ARG`, `UNBOX_EVALED_SLOT`). The GC replaces the node of a small `Int` by an indirection to the shared one, and does not redirect a cell whose node is already marked, so after a GC in the middle of the function the value that was read was a pointer. It made a compile of the compiler fail in `Mhs.WordMap.!`, at one setting of the sampler out of some 40 that were run. These two now follow indirections (3 more instructions). `Mhs.Compile` has the same bug.
  - **Tests:** `tests/JitAuto.hs` is run with `+RTS -j10,2` by the test suite, so the compiler that compiles it runs with the JIT too. A runtime built with `-DJIT_DEFAULT=1` has `-j` on from the start, and `-DSAMPLE_INTERVAL=10 -DSAMPLE_THRESHOLD=2` then makes nearly everything code. With just `-DJIT_DEFAULT=1`, i.e., `-j` as it is by default, 128 of the 130 tests of `tests/all.tests` pass: all but `TextOps` and `Throw`. With `bin/mhs` built with all three, 126 or 127 of the 130 tests of `tests/all.tests` pass (each run by itself, with a cache from a normal `mhs`): all but `TextOps` and `Throw`, and one or two of `Reflect` and `MVar`. `ThrowToSync` has failed in earlier runs. Which of these fail depends on where the samples fall, and what makes them fail is still there. None of the 5 is wrong code:
    - `Reflect` prints the graph of functions, where code shows as `compile`.
    - `TextOps` and `Throw` have a compiled loop that needs more than a time slice while another thread is runnable (a forcing loop over a list of 100000, and the busy loop `delay`). It starts over at each slice and never finishes. This is the open problem below.
    - `MVar` has two threads that print, and a reschedule for an install comes in the middle of a `putStrLn`, so the lines mix differently.
    - `ThrowToSync` prints `Uncaught child exception: thread killed`. One extra reschedule does this, with nothing compiled, so it is a race in the runtime and not in the JIT: a thread gets a second `killThread` while `childHandler` handles the first, the second is raised when the handler's mask ends, there is no handler any more, and `start_exec` only knows the `ThreadKilled` of the runtime (an `Int`), not the one `killThread` throws.
  - **Sanitizers:** the assembly evaluator, and so the JIT, is off in a build with a sanitizer (`ASM_HAVE_SANITIZER`). With that test taken out of `eval_asm_defs.h`, a build with `-fsanitize=address,undefined` runs `JitCompileC`, four of the benchmarks with `-j1000,100`, and the compile of the compiler with `-j1000,100` and with `-j1000,10` (8 s and 7 s, the same output) with no report from the JIT or the GC. So do the compiles of the compiler that write the cache (`-CW`) and read it (`-CR`), with `-j1000,100` and with `-j1000,2`. The only reports are the evaluator's conversions of `1e30` and a NaN to an `Int`, which `JitCompileC` does on purpose, and three in `lzma.h` when the cache is written (a `__builtin_clz` of 0 and the shift after it, and a misaligned store), which are not the JIT's.
  - **Open:**
    - Compiled code and threads: with several threads a reschedule also happens at the end of every time slice, and a compiled function that needs more than a slice then never finishes (also with `compile`, without `-j`); if the lost thunk is an `unsafePerformIO`, its effects happen again.
    - With `-j1000,2` a compile of the compiler takes 60G or 64G instructions, depending on where the nodes are (see the graphs of lifted functions above).
    - Calls between compiled functions go through the evaluator: a recursive function that is used by another one, a closure of a lifted function, and a partial application of code that is hot by itself.
    - A function that is compiled before all of it has been evaluated has redexes in it, and it calls the evaluator for them from then on.
    - A `case` of a `case` is not converted where an alternative that is not an atom would be in two places (175 in a compile of the compiler, see the commuting conversion above): the inner `case` is still a function of its own that is called through the evaluator. Sharing the alternative takes join points, i.e., labels with parameters in the code generator.
    - Many of the hot nodes are a few combinators of a function (213 of the 798 have 1 application node). They are compiled, and used until the function is.
    - A strict tail recursive loop in the evaluator leaves a chain of indirections that grows until the next GC, and the GC's mark follows it: in `NumericIntegration`, interpreted, the mark takes 0.38 s of the 1.45 s (11 GCs), although at most 12735 cells are in use. It follows 40 million indirections, in chains of up to 1.25 million. With a heap of 8M cells there are 53 GCs and the chains are up to 200 thousand long; it is the same 40 million, in 0.24 s. This is not the JIT, but the 2.6 s of the fixed interval above is this too: the same number of instructions as interpreted, and 1.5 s in the mark.
- **Remaining / planned optimizations:**
  - **Faster FFI calls:** Today every `LFFI` (`D_IO_CCALL`) call allocates `AP`s and falls back through `L_evala_top` → `evali` → `D_IO_CCALL` → `ffitab` wrapper (`mhs_to_*`/`mhs_from_*`) → `IO.>>=`/`IO.return` (`P`), and `withForeignPtr` adds `fp2p` + `seq` + `IO.>>=` wrappers around arguments. Adding compact argument/return type signatures and the raw C function pointer to `ffitab` entries would let the JIT inline the wrapper directly—unboxing/extracting arguments into AAPCS64 registers, calling the C function directly, and consuming/boxing the return value without `evali`, `mhs_*` wrappers, or `IO.>>=`/`P` allocation.
  - **Faster `Integer` in particular:** `nfibI 28` currently slows down (`449 ms → 533 ms`) because every `Integer` operation (`+`, `-`, `<`) expands into `IO.performIO`, nested `withForeignPtr` (`fp2p`, `seq`, `IO.>>=`), `new_mpz`, and `mpz_add`/`mpz_sub`/`mpz_cmp` (`D_IO_CCALL`), all bouncing through C `evali`. Beyond faster FFI / `withForeignPtr` lowering:
    - **Small-`Int` fast path / representation (`S# Int | J# ...` or inline tag/range check):** Most runtime `Integer` values fit in a 64-bit `Int`; handling small `Integer`s inline in arithmetic and comparisons without `new_mpz` allocation or C FFI calls would bring common `Integer` code close to `Int` speed.
    - **Direct GMP (`mpz_*`) calls:** For big integers, calling `mpz_*` directly from JIT code with `ForPtr` payloads rooted on `rstack_ptr` avoids `IO.performIO`/`IO.>>=`/`D_IO_CCALL` overhead.
  - **Evaluatedness & representation tracking:** Extend beyond `Int`/`Word`/`Int64`/`Double`/`Float` (constructors) and propagate across `Case`/function boundaries.
  - **Polymorphic / dictionary-passing calls (`nfibO`, `nfibD`):** `extract` currently stops at the `Cycle` on polymorphic recursive cores, leaving the inner loop uncompiled; extracting/specializing cyclic helpers or dictionary-applied cores would close that gap.
- **Tail-call vs. sub-evaluation helpers:**
  - `L_op_D_JIT` enters `jd_code` via `br x2` inside an active `L_evala` frame. JIT code must use `bl L_evala` for strict sub-evaluations that return to JIT code, and `br L_evala_top` (or `br L_evala_ret`) for tail calls so the C stack (`sp`) stays balanced.
- **Preserving source for serialization (`jd_orig` + `T_COMPILE`):**
  - `struct jit_desc` stores `NODEPTR jd_orig` (marked by GC `mark()`), passed via `Maybe a` to `IO.mkjit`. It is `NIL_NODEPTR` for the lifted helpers and the stubs (`mkjitstub`) of `Mhs.Compile`, which cannot be serialized; all code that `jit.c` makes has one (see "Every compiled function has a graph").
  - `find_sharing` traverses `jd_orig`, and `printrec` serializes `D_JIT` as `(compile <orig>)` (prefix) / `compile <orig>@` (postfix) using the `"compile"` (`T_COMPILE`, arity 1) primop. `T_COMPILE` compiles its argument with the JIT in the runtime (`jit.c`), so a compiled function that is read back is compiled again when it is first used; in a runtime without the JIT it is the identity (`CHKARG1; GOIND(x);`).
  - Trade-off: `jd_orig` keeps the original `AP` graph alive as long as the `D_JIT` node is live; `Mhs.Extract`/`Mhs.Reflect` could also inspect `jd_orig` if needed later.
- **Secondary unboxed entry point for basic-value functions:**
  - Functions that take/return basic unboxed values (`Int`, `Int64`, `Double`, `Word`, `Bool` — e.g., `nfib`) can expose a second entry point in `jit_desc` that accepts unboxed arguments in registers and returns the unboxed result in a register (`x0` / `d0`), avoiding `D_INT`/`D_DBL` node allocation and `L_evala` unwind overhead on known/recursive calls.
  - Considerations for this fast entry point:
    - **Strictness & arity:** Only usable at known-arity call sites (such as self-recursion or saturated direct calls) where arguments are already evaluated or forced by the fast entry; unknown/curried calls still enter `jd_code` via `L_evala`.
    - **Slice / preemption & stack overflow:** Tight recursive fast-path loops bypass `L_evala_top`, so they must still check stack bounds and decrement/check `rglob_slice_w` (yielding if needed) so concurrency and stack-overflow detection continue to work.
    - **GC & exceptions:** Any call out to allocation/GC must keep live `NODEPTR`s on the eval stack (`rstack_ptr`), and any path that raises a runtime exception must `EV_SAVE` before calling C.

## 11. What a Profiled Self-Compile Says About the JIT (2026-12-06)

- **Source:** an `mhs --profile` self-compile (`mhs-prof.prof`, 2026-12-05): 3.08G reductions, 9.0G unwinding steps, 3.48G cells allocated, costs charged per definition.
- **The profile is flat:** the top 10 definitions have 31% of the reductions, the top 50 70%, the top 100 85%, and the top 200 95%. The functions measured in section 10 (`IdentMap`, `WordMap`, and `Ord Ident`, which they call) are 23% of the reductions, so compiling just those gives at most 1.3x. Picking functions by hand cannot work; the JIT has to pick them itself (sparse sampling finds the hot ones), and then the question is the speedup of the code that is hot, not how much of it is covered.
- **Per-definition costs are misleading for the JIT, in two ways:**
  - **Combinators specialize themselves.** Partially applying a combinator function reduces it into a copy specialized to the argument: `elem dEqIdent` selects `==` from the dictionary once, and `map f` becomes a first-order function. So dictionaries and method selection are gone, and most higher-order code is first order, before anything gets hot. The 22% charged to instances (`inst$...`) is the methods' own work (e.g., comparing the `Text` of two `Ident`s), not the overloading. All the specialized copies are charged to the original definition, since it is the only one with a name. The callers sections of the report are the per-copy view (the caller is the definition that built the application): `Eq Ident` is spread over 461 contexts, `++` 305, `&&` 248, `WordMap.lookup` 201, but each is concentrated (the top 10 callers of `Eq Ident` have 95% of it).
  - **There are no calls to inline.** A use of `&&`, `||`, `fst`, `IdentMap.size`, or `Ident`'s `==` is a pointer to the definition's graph, and extraction copies it into the caller like the caller's own nodes. So the most called definitions (2–5 reductions per call) become a few instructions in each caller: code size, one copy per hot context, not time. A real call is left only where extraction stops: cycles (recursive functions such as `++`, `map`, `filter`, `Data.List.lookup`, and the loops of the maps, which become self loops or calls), depth and size cuts, redexes, and evaluated data. For the JIT the useful split of a profile is recursive versus non-recursive code, which a per-definition profile does not show.
- **So the map benchmarks are fair stand-ins** for the hot code: first order and monomorphic, like the specialized copies.
- **Estimate:** if the sampler gets 90–95% of the work into code, and code runs at the 3.25–4.3x of the map lookups, a self-compile gets 2.6–3.7x faster if garbage collection shrinks too, and 2.2–2.8x if GC time stays the same (it was about 11% of a self-compile on 2026-11-24). So JIT code must allocate less than the combinator graph, not just run faster. Expectation: **2–3x** on a self-compile, the same as the guess from before the JIT work started.
- **Independent of the JIT:** about 6% of the reductions are in two quadratic list idioms in the compiler, which no JIT fixes, and whose share grows as everything else gets faster:
  - `Desugar.newVars` is `deleteAllsBy (==)` over an infinite list of candidate names, and `dsBinds` calls it with every variable of the binding group, so each fresh name is compared with all of them. With `deleteAllBy` in `Exp.freeVars`, this is 3.9% (`deleteAllBy` and the `Eq Ident` it calls).
  - `TypeCheck.typeCheck` removes duplicate fixity exports with ``nubBy ((==) `on` fst)``: 2.5% (`nubBy`, its `filter`, `on`, and `Eq Ident`).
