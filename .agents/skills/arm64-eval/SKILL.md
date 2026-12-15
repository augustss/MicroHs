---
name: arm64-eval
description: >-
  Use this skill when modifying, extending, debugging, or benchmarking the
  MicroHs ARM64 assembly evaluator (src/runtime/eval_arm64.S,
  src/runtime/eval_asm.S, src/runtime/eval_asm_defs.h, and the assembly hooks
  in src/runtime/eval.c). Covers register conventions, Apple Silicon
  microarchitecture pitfalls, Mach-O/ELF syntax rules, C-sync invariants, and
  the interleaved benchmarking and verification procedure.
---

# MicroHs ARM64 Assembly Evaluator (`eval_arm64.S`)

## Architecture & Scope Rules

- **Standard configuration only:** `eval_arm64.S` must stay free of feature
  `#if` conditionals. Assembly is enabled by `HAS_ASM` in
  `src/runtime/eval_asm_defs.h` only when `WANT_ASM=1`, `BUMP_ALLOC=1`,
  `STACKOVL=1`, `WANT_OVERFLOW=0`, `EXTRASANITY=0`, `MAXSTACKDEPTH=0` on
  supported 64-bit targets (`__aarch64__`).
- **Single architecture dispatcher:** `src/runtime/eval_asm.S` includes the
  target `.S` file and expands to an empty translation unit when `HAS_ASM == 0`.
- **C-side discovery:** `mhs_has_asm` (FFI `"has_asm"`) exposes `HAS_ASM` to
  `src/MicroHs/Main.hs` and `Tools/Install.hs`.

## Register Convention & C Calls

Pinned callee-saved globals inside `L_evala` (never touch platform register `x18`):

| Reg | Alias | Purpose |
| :--- | :--- | :--- |
| `x0` / `w0` | `rn` / `rn_w` | Current `NODEPTR` (entry arg & return value) |
| `x19` | `rstk` | Entry `rstack_ptr` for current `L_evala` frame |
| `x20` | `rstack_ptr` | Pointer stack top (grows downward) |
| `x21` | `rstack_limit` | Pointer stack overflow limit |
| `x22` / `w22` | `rglob_slice` | Remaining reduction slice |
| `x23` | `rbump_ptr` | Bump allocator cursor |
| `x24` | `rbump_end` | Bump allocator end |
| `x25` | `rdispatch` | Base of `L_evala_jt` 16-bit offset table |
| `x26` | `reng` | `struct engine *eng` |
| `x27` | `rdint_tag` | `DATA_TAG_INT` (`0xf`) |
| `x28` | `rdind_tag` | `DATA_TAG_IND` (`0xb`) |

- **Before every C call** (including error/exception paths): flush mutable
  globals with `EV_SAVE`, and reload with `EV_LOAD` on return. This is required
  for `longjmp`-based exception handling and GC.
- **GC safety across recursive `bl L_evala`:** Heap `NODEPTR`s in registers do
  not move (MicroHs is non-moving mark-sweep), but any `NODEPTR` not reachable
  from `rstack_ptr` can be collected. Keep operands rooted on `rstack_ptr` until
  after all evaluations complete, and reload the redex `n` from `rstack_ptr`
  rather than relying on caller-saved registers.

## Apple Silicon Microarchitecture Pitfalls

1. **Avoid mismatched 16-byte `stp`/`ldp` vs 8-byte `str`/`ldr`:**
   On Apple Silicon, writing a 16-byte cell with `stp` and reading with 8-byte
   `ldr` (or writing two 8-byte pushes on `rstack_ptr` and reading with `ldp`)
   triggers ~15-cycle store-to-load forwarding stalls.
   - Always write heap cells with `SETCELL` (two 8-byte `str`s).
   - Always use individual 8-byte `ldr`/`str` on `rstack_ptr`.
   - On the C stack `[sp]`, match access widths (`stp`/`ldp` 16B↔16B, or
     `str`/`ldr` 8B↔8B).
2. **Keep the shared compact 16-bit offset jump table (`L_evala_jt`):**
   Do not replace it with inline threaded `NEXT` dispatch, a 64-bit pointer
   table, or `.p2align` handler padding. All three were benchmarked slower on
   Apple Silicon due to I-cache footprint and global-history ITTAGE indirect
   branch prediction.
3. **Keep slow paths out-of-line:**
   `ALLOC1`/`ALLOC2`/`ALLOC3` and C-call trampolines live out-of-line at the
   bottom of `.text` so hot paths have zero inline cold code.
4. **Short-string comparisons:**
   For `ByteString` comparisons (average identifier length ~10 bytes in
   self-compile), overlapping 8-byte and 4-byte loads (`rev` + unsigned `cmp`
   for lexicographical order) outperform an 8-byte loop with a byte-by-byte tail.

## Mach-O & ELF Assembler Rules

- **No `;` instruction separators:** On ARM64 Mach-O, `;` starts a line comment.
  Always use multi-line `.macro` definitions instead of `#define ... ; ...`.
- **Zero relocations in `L_evala_jt`:**
  - Prefix internal jump-table targets with `L_` (local Mach-O symbol).
  - Use `.short L_op_... - L_evala` (do not use `>> 2`).
  - **Never place `.p2align` between `L_evala:` and `L_evala_jt` targets**, or
    the Mach-O assembler cannot resolve label differences at assembly time.
- **Cross-OS macros:** Always use `SYM(name)`, `LOAD_ADDR reg, sym`,
  `RODATA_SECTION`, `FUNC_START`, and `FUNC_END`.

## Tag Encoding & C-Sync Invariants

- **`D_IND` bit-test order:** `DATA_TAG_IND` (`0xb`) has both bit 0 (data) and
  bit 1 (virtual) set. Always test bit 0 (`tbnz reg, #0`) **before** bit 1
  (`tbnz reg, #1`).
- **Named constants & macros:** Use `ASM_CONSTR_MASK` / `BRANCH_IF_NOT_CONSTR`,
  `DEF_ARITH_OP`, `DEF_UNINT_OP`, `DEF_CMP_OP`, `DEF_BSCMP_OP` — avoid raw hex
  masks or copy-pasted operator bodies.
- **Sync contract:** Any change to tag order/values (`D_NONE..TAG_EVALA_LAST`),
  bit-tag encodings, or C struct offsets MUST update:
  1. `src/runtime/eval.c` (plus `_Static_assert`s verifying every new tag/offset/size)
  2. `src/runtime/eval_asm_defs_<arch>.h` (regenerate with `make gen-asm-defs`, and update `src/runtime/gen_asm_defs.c` / `src/runtime/eval_asm_defs.h` if adding new constants)
  3. `src/runtime/eval_arm64.S` (`L_evala_jt` order and handlers)
- **Preserve `SANITY=1` checks:** Keep runtime type checks matching C under
  `SANITY=1` (e.g., `D_INT`, `D_FORPTR` + `finalizer->fptype == FP_BSTR`).

## Verification & Benchmarking Checklist

1. **Build both assembly and C-fallback configurations (zero warnings):**
   ```sh
   make bin/mhs bin/mhseval
   cc -Wall -Werror -O3 -DWANT_ASM=0 -Isrc/runtime -Isrc/runtime/unix \
     src/runtime/main.c src/runtime/eval.c src/runtime/eval_asm.S \
     src/runtime/comb.c -lm -o /tmp/mhseval_noasm
   ```
2. **Check `.text` / `.const` code size:**
   ```sh
   cc -c -O3 -Isrc/runtime -Isrc/runtime/unix src/runtime/eval_asm.S -o /tmp/eval_asm.o
   size -m /tmp/eval_asm.o
   ```
3. **Verify correctness:**
   - Self-compile `.comb` output must be bit-identical (`cmp`) against the
     baseline binary:
     `MHSDIR=. bin/mhs -imhs -isrc -o out.comb MicroHs.Main`
   - Run targeted edge-case tests under both normal heap and tiny heap
     (`+RTS -H40K -RTS`) to stress GC across slow-path evaluations.
   - Before finalizing a kept change, run the full test suite (`tests/all.tests`
     and `tests/err.tests` via `make runtestmhs` or `tests/Makefile`).
4. **Interleaved A/B benchmarking (3 pairs):**
   - Save baseline and candidate binaries with **identical path lengths** (e.g.,
     `mhs_base` vs `mhs_cand`) and identical `-o` output path lengths to avoid
     argv/environment layout drift.
   - Interleave 3 mirrored pairs: `base cand cand base base cand`.
   - Always pass `MHSDIR=.`, `/usr/bin/time -l`, and `+RTS -v -RTS`:
     ```sh
     for tag in base cand cand base base cand; do
       /usr/bin/time -l env MHSDIR=. "$DIR/mhs_$tag" +RTS -v -RTS \
         -imhs -isrc -o"$DIR/out_$tag.comb" MicroHs.Main 2>&1 \
         | grep -E "real|user|total expired|gc expired|instructions retired|cycles elapsed"
     done
     cmp "$DIR/out_base.comb" "$DIR/out_cand.comb"
     ```
   - Report averages across all 3 pairs for user time, mutator time (`total - gc`),
     instructions retired, cycles elapsed, and `eval_asm.o` section size delta.
