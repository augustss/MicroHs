Simple benchmarking machinery to compare how a set of benchmarks performs when changes have been made to the runtime.

Run `make build` to build the benchmarks. Run `make bench` to run them and collect their results. The results are written to `results/`, into a time-stamped JSON file.

Each benchmark's executable is run 5 times by default (`make bench RUNS=10` to override). The report keeps every sample plus the min and median for the wall-clock fields (`total_time_secs`, `gc_time_secs`). The actuall wall-clock times can be a bit noise, but other things like reductions and allocations numbers appear to be deterministic.

## Comparing versions

`compare.sh` compares the benchmarks between versions of MicroHs, e.g., a
release and the working tree:

    benchmarks/compare.sh v0.16.9.0 .
    make compare REVS="v0.16.9.0 ." RUNS=10      # the same, from benchmarks/

Each argument is a git revision (a tag, a branch, or a commit), or `.` for
the working tree. For each one the script exports the revision to
`build/src-HASH`, builds its `bin/mhs` with `make bin/mhs`, and compiles the
benchmarks of the working tree with it, with the libraries and the runtime
of that version. With `-s` it builds the compiler from the sources first,
to include compiler changes that are not in `generated/mhs.c` yet.

It checks that every version prints the same output, and then runs each
benchmark `RUNS` times (`-n`, default 5) for every version, interleaving
the versions, so that a change in the load of the machine affects them
alike. It collects:
- the wall clock time, the maximum RSS, and (on macOS) the instructions
  retired, from `/usr/bin/time`;
- the GC time, reductions, cells allocated, GCs, and max cells used, from
  the `+RTS -v` output.

All the samples are written to `results/compare-TIME.csv`. A table with the
median of each value for every benchmark and version, the change from the
first version, and the geometric mean of the changes, is written to
`results/compare-TIME.md` and printed. Instructions and reductions are
deterministic, so they show small changes that the wall clock time does
not.

## The JIT compiler

`jit.sh` times the runtime JIT compiler (`Mhs.Compile`, `src/runtime/jit.c`)
on the insert and lookup of `Mhs.WordMap` and `MicroHs.IdentMap`:

    benchmarks/jit.sh
    make jit                                     # the same, from benchmarks/

It compiles `Jit/MapCompile.hs` with the libraries and the runtime of the
working tree, and runs it once for each function. The table has the time of
the first compilation of the function, the average of the following ones, and
the run time of 100000 inserts or 1000000 lookups before and after, with the
speedup. On macOS a second table has the instructions and cycles of a
compilation, from `/usr/bin/time -l`. The comment at the top of
`Jit/MapCompile.hs` says what is measured and why; the function must have been
used before it is compiled, since only what has been evaluated is code.

The JIT compiler exists in runtimes with the assembly evaluator (ARM64 and
x86-64 on Unix).

## The `nofib` suite

`nofib.py` builds, calibrates, and benchmarks the runnable programs from GHC's
`nofib` suite (`imaginary`, `spectral`, `real`), comparing MicroHs interpreted,
MicroHs with `+RTS -j`, and `ghc -O2`:

    benchmarks/nofib.py all -n 3
    make nofib                                   # the same, from benchmarks/

Subcommands can also be run individually:

- `benchmarks/nofib.py setup` — shallow-clones `nofib` into
  `benchmarks/build/nofib/src` and installs the required `mhs:*` packages
  (`containers`, `mtl`, `random-mhs`, `parsec`, `time`, `parallel`) into
  `benchmarks/build/nofib/pkgdb`.
- `benchmarks/nofib.py build` — compiles every benchmark with `mhs` and
  `ghc -O2`.
- `benchmarks/nofib.py calibrate` — warms up binaries, checks exact stdout
  agreement across `mhs`, `mhs -j`, and `ghc -O2`, and chooses a `FAST`/`NORM`/`SLOW`
  input size.
- `benchmarks/nofib.py bench -n 3` — runs interleaved timing rounds, writes JSON
  results to `benchmarks/results/nofib-<time>.json` (and `nofib-latest.json`),
  and prints geometric means by category.
- `benchmarks/nofib.py summary [FILE]` — prints the category summary from a
  saved JSON file.

All cloned sources, package databases, and compiled binaries live under
`benchmarks/build/nofib/` (gitignored). Use `--filter SUBSTR` to run a subset
(e.g., `--filter queens` or `--filter spectral/`).

## Files

- `compare.sh` - compares versions, see above
- `jit.sh` - times the JIT compilers, see above
- `nofib.py` - builds and benchmarks GHC `nofib` programs, see above
- `Jit/MapCompile.hs` - the program that `jit.sh` runs
- `Util/` - contains drivers and helpers
  - `BenchmarkHarness.hs` -
  - `Json.hs` - Defines a datatype for JSON, and a renderer.
  - `RunStats.hs` - Defines a datatype to represent the output from `+RTS -v -RTS`, and implements a parser to construct it from said output.
- `Loads/` - contains the actual programs that will be executed
  - `ExprEval.hs` - Generates and evaluates a tree-shaped AST
  - `FibInteger.hs` - Double-call fibonacco with `Integer`s.
  - `FibInt.hs` -  Double-call fibonacci with `Int`, to compare with the `Integer` version.
  - `FibTail.hs` - Fibonacci with tail-recursion, to see if it is optimized.
  - `ForkJoin.hs` - Forks some green threads and joins them, to exercise green thread performance.
  - `ListFusion.hs` - Builds a list via `[1..n]`, filters, maps, and sums it, to check how well producer/transformer/consumer list fusion (deforestation) works. (spoiler, there is no deforestation in mhs).
  - `MergeSort.hs` - Classic mergesort of lists of numbers.
  - `NFib.hs` - Counts the number of calls. I include this as it is a 'classic' benchmark.
  - `NumericIntegration.hs` - Strict Double accumulation in a tight loop.
  - `PrimeSieve.hs` - Prime counter, using nested lazy list filters.
  - `TightIntLoop.hs` - Int accumulator, tail recursive.
