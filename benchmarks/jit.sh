#!/bin/sh
# Timing of the JIT compilers: Mhs.CompileC, the compiler in the runtime
# (src/runtime/jit.c), and Mhs.Compile, the same compiler in Haskell.
# It compiles and runs Jit/MapCompile.hs (see there for what is measured)
# with the libraries and the runtime of the working tree, and prints
#  - the time of a compilation, and the run time of the function before and
#    after it, for the insert and lookup of Mhs.WordMap and MicroHs.IdentMap;
#  - on macOS, the instructions and cycles of a compilation, from
#    /usr/bin/time -l of a run with COMPILES compilations and one with none.
# The results are in AsmEval.md.
#
# Usage: benchmarks/jit.sh [-m MHS] [-n RUNS] [-H HEAP]
#   -m MHS   the compiler to compile the benchmark with (default bin/mhs)
#   -n RUNS  timed runs of the work, of which the best counts (default 5)
#   -H HEAP  the heap size (default 80M)
set -e
cd "$(dirname "$0")/.."

MHS=bin/mhs
RUNS=5
HEAP=80M
while getopts m:n:H: opt; do
  case $opt in
    m) MHS=$OPTARG ;;
    n) RUNS=$OPTARG ;;
    H) HEAP=$OPTARG ;;
    *) echo "Usage: $0 [-m MHS] [-n RUNS] [-H HEAP]" >&2; exit 2 ;;
  esac
done

EXE=benchmarks/JitMapCompile.exe
FUNS="WordMap.insert WordMap.lookup IdentMap.insert IdentMap.lookup"

# The JIT is in the runtime, so use the runtime of the working tree.
MHSDIR=. "$MHS" -i -ilib -ilib/libmhs -imhs -isrc -ibenchmarks Jit.MapCompile -o$EXE

run() { $EXE +RTS -H$HEAP -RTS "$@"; }

echo "Times in ms: the first compilation, the average of the following ones,"
echo "and the best of $RUNS runs of the work, interpreted and compiled."
echo
printf '%-16s%-3s%10s%10s%10s%10s%8s\n' function "" first more interp compiled speedup
for f in $FUNS; do
  for c in hs c; do
    run $f $c $RUNS
  done
done

# The instructions retired and the cycles of a process.
counts() {
  /usr/bin/time -l $EXE +RTS -H$HEAP -RTS "$@" 2>&1 >/dev/null |
    awk '/instructions retired/ { i = $1 } /cycles elapsed/ { c = $1 } END { print i, c }'
}

if [ "$(uname)" = Darwin ]; then
  echo
  echo "Per compilation, from runs with COMPILES compilations and with none"
  echo "(the cycles of a short compilation drown in the noise of the rest of the run):"
  echo
  printf '%-16s%-3s%14s%14s\n' function "" instructions cycles
  for f in $FUNS; do
    for c in hs c; do
      if [ $c = hs ]; then n=20; else n=1000; fi
      a=$(counts $f $c 0 0)
      z=$(counts $f $c 0 $n)
      echo "$f $c $n $a $z" |
        awk '{ printf "%-16s%-3s%14.0f%14.0f\n", $1, $2, ($6 - $4) / $3, ($7 - $5) / $3 }'
    done
  done
fi
