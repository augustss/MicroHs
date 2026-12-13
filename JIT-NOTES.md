# MicroHs ARM64 JIT — Working Notes & Handoff

Branch: `asm-eval` (latest before this file: `74ac0f4e`, 2026-12-09).

## Recent Commits on `asm-eval`
- `5fa65ab2`: Return constructors and literals directly without `JH_TOP`.
- `af8ab8d0`: Inline WHNF constructor peek (`JB_EVAL_CONSTR`) for variable case scrutinees.
- `c0c3546e`: Direct tail calls to `D_JIT` (`JB_TAIL_JIT`) and pre-push spine (`JB_PUSH_SPINE`) for multi-arg tail calls; fixed arity-0 forwarding stub (`jc_mkstub(bool direct)`).
- `607f42e0`: Lowered default sample threshold from `20` to `8` (`-j1000,8` default).
- `9e8ed9c3`: Fixed `resched()` livelock and IO duplication across blocking operations via on-demand C-stack frame checkpointing; added `tests/JitResched.hs` + `tests/JitResched.ref` (in `tests/all.tests`) and updated `doc/MicroHs.md`.
- `74ac0f4e`: Regenerated `generated/{base.pkg,install.c,mhs.c,mhseval.js}` after merging `master` (`f68a8c13` `libexec/cpphs`), fixing the `testpreprocessorpaths` CI failure.

## Performance Snapshot (Apple Silicon)
Reproducing `timemhscompile` with any binary:
```sh
bin/mhs +RTS -j -RTS -z -a~/.mcabal/mhs-0.17.8.0 -imhs -isrc MicroHs.Main -o/tmp/out.comb
```
Full self-compile:
```sh
MHSDIR=. bin/mhs +RTS -j -RTS -imhs -isrc MicroHs.Main -o/tmp/out.comb
```

3-pair interleaved A/B numbers (`607f42e0` vs `9e8ed9c3`, bit-identical `.comb` outputs):
- `timemhscompile` (`-z -j -a base`): `1.8315s` -> `1.8623s` (`+1.68%`), 433M cells, 12 GCs, 10,097 functions compiled (8.87 MB code, +103 KB for inline 2-insn unlinks).
- Full self-compile (`+RTS -j`): `3.8539s` -> `3.9355s` (`+2.12%`).

### Profiling Breakdown of `timemhscompile -j` (~1.84 s baseline)
- ~29.5% JIT-compiled code
- ~25.7% `L_evala` core (`L_evala_ap_loop` ~9.3%, `L_evala_data` ~4.6%)
- ~13.7% GC `mark`
- ~7.2% interpreted combinators
- ~6.4% LZMA
- ~5.0% JIT compiler + sampling
- ~2.9% bump allocator (`L_bump_refill_asm` ~2.2%)

## On-Demand `resched()` Checkpointing Design (`9e8ed9c3`)
MicroHs green threads have no saved stacks: `resched()` discards both C and eval stacks via `longjmp(sched, mt_resched)` and restarts from `mt->mt_root`.

### Why Not Eager Continuation Lifting
Prototyped lifting every non-tail call out of `case` scrutinees / `let` / `seq` into heap continuation closures. It passed all livelock/IO tests, but cost **+13.8%** on `timemhscompile` and **+25.1%** on full self-compile (+246M cells, +5 GCs, +4,431 functions) because `State` binds and dictionary comparisons allocated closures on every call and broke `self_loop`. Reverted in favor of on-demand checkpointing.

### Current Implementation
- **`struct jit_frame` (48 bytes on C stack, linked via `jit_frame_top`)**:
  - `+0`: `jf_saved_rstk`, `+8`: `jf_ret_pc` (`x30`) — shares `L_evala`'s exact `[rstk, x30]` pair so `EVALA_RET` returns directly to JIT code (single `blr`/`ret` pair, **no RSB doubling**; an earlier 32B wrapper + `bl L_evala` cost +4.6–5.1% purely from Return Stack Buffer doubling).
  - `+16`: `jf_prev`, `+24`: `jf_top_addr` (`&jit_frame_top`), `+32`: `jf_stk` (`rstack_ptr`), `+40`: `jf_arg` (`rn` = thunk `c`, or `NIL` for self-loop yield).
- **`L_jit_evala` (helper 11)**: pushes the 48 B frame, links `jit_frame_top`, sets `rstk = rstack_ptr`, and branches directly to `L_evala_top`.
- **JIT call sites (`jc_x_jit_evala`)**: after `blr L_jit_evala`, emit a 2-instruction unlink (`ldp x9, x10, [sp], #32; str x9, [x10]` via generalized `JI_CPOP2`).
- **`L_jit_yield_loop` (helper 12)**: links the same 48 B frame with `jf_arg = NIL`, calls `slice_end(NIL)`, unlinks on return.
- **`jit_checkpoint_frames()` (called in `resched()` before `cleanup()`)**: walks `jit_frame_top` innermost-to-outermost, finds each frame's function on the eval stack (a compiled function keeps its own node in one of its slots; `jit_find_site` looks from `jf_stk` to the outer frame's `jf_stk` for a `D_JIT` node with `jf_ret_pc` in its code, so it does not scan `all_jits`), and matches `jf_ret_pc` against `jd->jd_aux` (`struct jit_site[]`):
  - `JSF_YIELD` (self-loop): overwrites `redex` with `(((self a_0) ... a_{arity-1}))`.
  - `L_jit_evala` site: allocates a zero-code continuation `struct jit_desc` (`jd_code = L_jit_resume`, `jd_size = 0`) holding the function's own eval-stack slots (cloning `D_JIT` `self` with `JIT(sc) = jd` for `arity == 0`) plus any `JB_SAVE` unboxed C-stack words boxed as `D_INT64` (never interned by GC), and overwrites `redex`. For a self-loop or `arity == 0` the redex becomes `k c`. A function that has its arguments on the spine gets them again as arguments of the continuation: the redex becomes `k c a_1 ... a_n` (arity `n + 1`, new application cells for all but the last), so the evaluator pushes a spine with the arguments when it enters `k`. (The continuation does not keep the old spine cells, which can be shared and can become indirections, and it has no placeholder cells that a GC with reductions could reduce.)
- **`L_jit_resume`**: shared assembly entry point (~30 insns) that checks eval stack and arity, pops `k c` (or peeks it when it is the redex, arity 1), restores the function's eval-stack slots and `D_INT64`-boxed C-stack words, and `br`s to `resume_pc`.
- **GC & Exceptions**: `gc()` marks `jf->jf_arg` in `jit_frame_top`; `all_jits` sweep only frees code + site table when `jd->jd_size > 0`; `jit_frame_top` is saved/restored across `T_CATCHR` (`hdl_jf`), `rnf_rec`, `cleanup()`, and uncaught `raise_exn()`.

## Peak C-Stack Depth Measurements (512 KB macOS Pthread Limit)
Measured via 4 MB C-stack sentinel painting (`total_peak`), comparing `607f42e0` (16 B `L_evala` frames) vs `9e8ed9c3` (48 B `L_jit_evala` frames):

| Workload | No JIT | Old JIT (16 B) | New JIT (48 B) | Peak `jit_frame`s | Peak eval stack |
|---|---:|---:|---:|---:|---:|
| `timemhscompile` (`-z -j -a base`) | 311.6 KB | 156.4 KB | **466.5 KB** | 9,903 | 49,529 |
| Full self-compile (`+RTS -j`) | 238.8 KB | 120.1 KB | **357.3 KB** | 7,582 | 37,923 |
| `tests/JitAuto.hs` (`-j10,2`) | — | 316.6 KB | **941.2 KB** | 19,991 | 60,047 |
| `tests/JitResched.hs` (`-j10,2`) | — | — | 10.1 KB | 4 | 132 |
| `mySum [1..5000]` (`x + mySum xs`, `-j10,2`) | — | 157.4 KB | **313.4 KB** | 4,992 | 19,990 |
| `ack 3 9` (compiled) | — | 128.7 KB | 160.7 KB | 1,976 | 12,008 |
| `nfib 30` (compiled) | — | 8.0 KB | 8.0 KB | 1 | 110 |

**Takeaway for future OS threads**: `timemhscompile -j` (466.5 KB) is near macOS's 512 KB secondary-thread default, and `JitAuto -j10,2` (941.2 KB) exceeds it. When adding OS threads, either:
1. Set `pthread_attr_setstacksize(&attr, 8 * 1024 * 1024)` (pages commit lazily on macOS), or
2. Move the 32 B checkpoint payload (`jf_prev`, `jf_stk`, `jf_arg`, `jf_ret_pc`) to a separate growable/mmap'd side stack (dropping JIT back to 16 B/frame on the C stack).

## Important Invariants & Gotchas
- **ARM64 / Apple Silicon**:
  - Never use `stp` to write 2-word heap cells (`eval_arm64.S` / `jit.c`); separate `str`s avoid store-forwarding stalls.
  - Keep `bl`/`ret` strictly paired (RSB); do not add extra wrapper `bl`s on hot paths.
  - Avoid `.p2align` inside `L_evala_jt`'s `.short L_op - L_evala` range (Mach-O `ltmp` relocation error).
  - Always verify both `WANT_ASM=1` and `WANT_ASM=0` with `-Wall -Werror`, and check `CONF=micro` + `BUMP_ALLOC=0`.
- **JIT internals**:
  - `jc_x_call` uses `JR_R2` (`x2`) for the helper address — never pass live values in `JR_R2` across `jc_x_call`.
  - Keep `evala_jit_helpers[0..10]` indices stable for `Mhs.Compile`; `Mhs.Extract` reads `offsetof(struct jit_desc, jd_refs)` via `rts_info`.
  - `gc()` interns small `D_INT` nodes into `D_IND` but never interns `D_INT64`, so `D_INT64` is safe for raw 64-bit `JB_SAVE` words (`Int`, `Int64`, `Double`, `Float`).
  - `tests/preprocessor-paths.sh` requires `generated/mhs.c` to include `f68a8c13` (`libexec/cpphs`); remember to regenerate `generated/` after merging compiler changes from `master`.

## Repo / Branch Housekeeping
- All local branches pushed to `origin` (`master`, `engine`, `liftdict`, `asm-eval`, etc.), except `typefamily` (diverged from `origin/typefamily`; intentionally left alone).
- `.agents/skills/arm64-eval/SKILL.md` is committed on `asm-eval` with the ARM64 evaluator register conventions, microarchitecture pitfalls, and benchmarking/verification procedures.
