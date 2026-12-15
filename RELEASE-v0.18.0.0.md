# New in MicroHs 0.18.0.0

MicroHs 0.18.0.0 is a major release featuring native assembly evaluators and a JIT compiler for ARM64 and x86-64, OS-threaded safe FFI with callbacks, concurrent independent runtime engines, a much more complete JavaScript/WASM FFI, a language server with a VS Code extension, and prebuilt binary releases.

## Highlights

 * **Assembly evaluators and JIT compiler (ARM64 and x86-64 on Unix):** Hand-written assembly evaluators are now enabled by default on ARM64 and System V x86-64, paired with an in-runtime JIT compiler (`+RTS -j -RTS` for automatic hot-node compilation, and `Mhs.Compile` for explicit compilation). Compiled code interoperates transparently with the interpreter, supports serialization, and preserves green-thread preemption. Self-compiling the compiler runs roughly 3x faster with `+RTS -j` (see [Compiling functions to machine code](https://github.com/augustss/MicroHs/blob/master/doc/MicroHs.md#compiling-functions-to-machine-code) and [doc/JIT.md](https://github.com/augustss/MicroHs/blob/master/doc/JIT.md)).
 * **OS-threaded safe FFI and callbacks:** `foreign import ccall` calls marked `safe` (or unannotated, which is now `safe` per the Report) run on OS worker pool threads without blocking other Haskell green threads, and external C / worker threads can safely call back into Haskell via `foreign export` and `StablePtr` (see [Calling Haskell from C](https://github.com/augustss/MicroHs/blob/master/doc/MicroHs.md#calling-haskell-from-c)).
 * **Concurrent MicroHs engines (`Mhs.Engine`):** Multiple independent MicroHs runtimes can now run in parallel on separate OS threads, communicating via `ByteString` mailboxes (`newEngine`, `sendEngine`, `receiveMailbox`) (see [Concurrent engines](https://github.com/augustss/MicroHs/blob/master/doc/MicroHs.md#concurrent-engines)).
 * **Much better JavaScript / Emscripten support:** Full GHC-WebAssembly-style `foreign import javascript` (synchronous `unsafe` and asynchronous Promise-based `safe` imports, `$1, $2, ...` placeholders), `GHC.Wasm.Prim` (`JSVal`, `JSString`, `syncCallback`/`asyncCallback`/`"wrapper"`, `JSException`), event-loop suspension without ASYNCIFY, and `browser` / `browser_js` / `browser_rts` targets (see [JavaScript](https://github.com/augustss/MicroHs/blob/master/doc/MicroHs.md#javascript)).
 * **Language server (`mhs-lsp`) and VS Code extension:** A minimal LSP server with diagnostics, hover, go-to-definition (including library sources via `--lib-source`), `.cabal` `hs-source-dirs` support, and a companion VS Code extension with a Run command (see [Language server](https://github.com/augustss/MicroHs/blob/master/doc/MicroHs.md#language-server)).
 * **Role annotations and `Coercible` soundness:** `type role` annotations (`phantom`, `representational`, `nominal`) are now supported, `coerce` checks that newtype constructors are in scope, and `DerivingVia` now works on `data` types as well as `newtype`s.
 * **Prebuilt binary distributions and `ghcup`:** Releases now provide binary distributions (macOS, Linux x86-64/x86/Alpine, Windows) with `ghcup` metadata.

## Language
 * `RoleAnnotations`: `type role` declarations are now parsed and enforced when solving `Coercible` constraints.
 * `coerce` now only unwraps a `newtype` when its constructor is in scope (matching GHC).
 * `DerivingVia` is now allowed on `data` types, not only `newtype`s.
 * `foreign import ccall "dynamic"` is now implemented.
 * `foreign import` without a safety annotation now defaults to `safe` (per the Haskell Report and GHC).
 * Type checker fixes:
   * Solve `case` scrutinee constraints (such as `HasField` from `r.f`) before checking GADT pattern arms.
   * Report existential type variable scope escape errors directly.
   * Report out-of-range character escapes during lexing.

## Compiler
 * `CPP` is now recognized after a comma in a `LANGUAGE` pragma, and the preprocessor defines `os_HOST_OS` and `arch_HOST_ARCH` as GHC does.
 * Compilation cache files now include the compiler version header, cache `.hs-boot` modules, and prune entries for deleted modules.
 * Installed packages use a precompiled `eval.o` when up to date, speeding up compilation of executables, and `make install` registers `base` and its bundled packages for Cabal.
 * `cpphs` is now installed into `libexec/` rather than `bin/`.
 * Faster compiler internals: dictionary binding substitution shares method selections, `WordMap` replaces `IntMap` with `Word` UVars, `IdentMap` balancing and prefix checks are cheaper, and several quadratic/cubic compiler paths were eliminated.
 * Help and version flags after `--` are no longer consumed by `mhs`.

## Interactive mode
 * New `:browse` command to list the exports of a module.
 * Tab completion now includes names defined at the interactive prompt.

## Libraries
 * **`Mhs.Compile`:** Exports `compile :: a -> a` and `compileIO :: a -> IO a` for invoking the runtime JIT compiler (a no-op on platforms without a JIT).
 * **`Mhs.Engine`:** API for spawning and messaging concurrent MicroHs engines (`newEngine`, `engineId`, `sendEngine`, `receiveMailbox`).
 * **`Mhs.Extract`:** Extracts the combinator subgraph of a runtime function value (`extractionProg`, cell/node types), alongside improvements to `Mhs.Reflect` (pretty printing, `hReflect`, `.combffi` definition names, sharing preservation).
 * **`GHC.Wasm.Prim` / `Mhs.Wasm.Prim`:** `JSVal`, `JSString`, `JSException`, and JS callback wrappers for the Emscripten/browser targets.
 * **`System.Directory` and `System.FilePath`:** GHC-compatible `System.Directory` API (including `getModificationTime` and `getAccessTime`) and a native `System.FilePath` module.
 * **`System.IO`:**
   * Implemented `hSeek`, `hTell`, and `hIsSeekable` for seekable binary/memory/buffered handles (with a new `seekb` method on `BFILE`).
   * Implemented `hSetFileSize` (with a new `setfilesizeb` method on `BFILE`).
   * Fixed `ReadWriteMode` truncating existing files to 0 in `openFile` / `openBinaryFile`.
   * Flush dirty buffered writes in `hFileSize` before `fstat`, and guard `hFileSize` against closed/semi-closed handles.
   * Handles now use an `MVar HandleState` instead of an `IORef` for thread safety.
 * **`System.Process` / `System.Cmd`:** Implemented `rawSystem` and `readProcessWithExitCode`, added proper POSIX and Windows shell quoting for `callProcess`/`rawSystem`/`readProcess*`, and decoded POSIX `waitpid` exit status in `system`.
 * **`Control.Exception` / concurrency:**
   * Added the `NonTermination` (`<<loop>>`) exception.
   * Deadlocked threads now receive `BlockedIndefinitelyOnMVar` rather than immediately aborting.
   * Uncaught exceptions in child threads and weak finalizers are reported to `stderr`.
   * Fixed `MVar` deadlock via direct handoff and separate take/put queues; fixed `STM` rollback, `catchSTM`, and nested `orElse`; fixed `forkIOWithUnmask`, `MaskedUninterruptible` across `catch`, pending async exception delivery on unmasking, and unmasked self-`throwTo`.
   * Preserved `errno` per Haskell thread (and enabled `errno` on Windows).
 * **Other additions & fixes:**
   * `Data.Text.Lazy` missing functions fixed (avoiding accidental `Data.List` re-exports); `Ord Text` defines `compare`.
   * `fromIntegral` between machine integer types avoids going through `Integer`; `Num` gains `_fromWord` and direct `_fromInt`/`_fromWord` instances.
   * Direct primitive `Functor`/`Applicative`/`Monad` instances for `IO`.
   * Added `Text.Show.Functions`, `System.Environment.Blank`, `Foreign.Concurrent`, `Foreign.Marshal.Pool`, `Debug.Trace.traceShow`, pointer equality for mutable arrays, `Semigroup`/`Monoid` instances for `Alt`/`Const`/`Void`, and `Data` for functions.
   * Fixed `Data.ByteString` / `Foreign.Ptr` `CLLong`/`CULLong` 64-bit peeks/pokes and GMP IEEE-754 nearest-even rounding for `Double`/`Float`.

## Runtime
 * **ARM64 and x86-64 assembly evaluators (`eval_arm64.S`, `eval_x86_64.S`):** Enabled by default on supported Unix systems (`WANT_ASM=1`), including fast inline combinators, bump allocation, and ByteString comparisons.
 * **JIT compiler (`extract.c`, `jit.c`, `jit_arm64.c`, `jit_x86_64.c`) and hot-node sampler (`+RTS -S`, `+RTS -j`, `+RTS -dj`):** Compiles hot partial applications into native code with unboxed `Int`/`Int64`/`Double`/`Float` arithmetic, tail self-loops, batched bump allocation, direct PC-relative calls/tail-jumps, W^X executable memory (`MAP_JIT` on macOS, batched page-granular `mprotect` on Linux), and on-demand `resched()` checkpointing.
 * **Per-engine runtime state (`struct engine`):** Runtime state is encapsulated in `struct engine` for multi-engine concurrency (`WANT_ENGINES`) and clean teardown, with `ERR` vs `FATAL` error splitting.
 * **OS thread pool (`WANT_THREADS`):** Safe C foreign imports execute on per-engine worker threads while green threads continue running; external OS threads can call back into Haskell safely.
 * **Evaluator & GC improvements:**
   * Downward-growing pointer evaluation stack, split `evali`/`evalprimop`/`evalprimret` core, specialized 1- and 2-field `V_CONSTR`, 3-argument `T_IO_THEN`, multi-word bump allocator refills, and full-laziness preservation in `B'` and `Z`.
   * Improved GC reductions with configurable `gc_red` policy (default `pow2`), stack pre-marking, and additional reduction rules.
   * Turned off `Int`/`Int64` overflow checking by default (matching GHC; opt-in via `-DWANT_OVERFLOW=1`).
   * Fixed streaming LZMA compressor infinite loop on inputs larger than `blockSize` and moved its 256 KB hash table off the C stack.
   * Numerous GC rooting, weak pointer, array, `rnf`, deserialization-during-GC, and FreeBSD (`get_executable_path`) fixes.

## Tools, packaging, and documentation
 * Added `mhs-lsp` and its VS Code extension under `src/LSP/`.
 * Added `benchmarks/compare.sh` and `benchmarks/jit.sh` for interleaved version and JIT benchmarking.
 * Added [doc/JIT.md](https://github.com/augustss/MicroHs/blob/master/doc/JIT.md) describing the assembly evaluator and JIT internals, and expanded [doc/MicroHs.md](https://github.com/augustss/MicroHs/blob/master/doc/MicroHs.md) with documentation for `Mhs.Compile`, `Mhs.Engine`, `mhs-lsp`, and the JavaScript FFI.
 * Added CI binary distribution builds and `ghcup` release metadata.

## Incompatible changes
 * The combinator file format is now version `9.3`, so `.comb` files and packages from earlier versions must be rebuilt.
 * Compilation cache files include the compiler version and must be regenerated.
 * `foreign import` without a safety annotation is now `safe` (running on a worker thread on platforms with `WANT_THREADS`); annotate cheap non-blocking C imports as `unsafe`.
 * Arguments in `"value"` and `javascript` foreign imports are now numbered from `$1` instead of `$0`.
 * `coerce` now requires the relevant `newtype` constructors to be in scope.
 * `Int` and `Int64` arithmetic no longer checks for overflow by default.
 * `Mhs.IntMap` has been renamed to `Mhs.WordMap`, and `cpphs` is now installed in `libexec/` rather than `bin/`.
