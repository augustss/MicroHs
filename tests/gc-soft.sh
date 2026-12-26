#!/bin/sh
# Check the -g soft GC limit flag: a garbage-allocating program run
# with a small soft limit (so collections happen long before the
# heap is full) still produces the correct result, -g is accepted
# inside +RTS ... -RTS instead of being a usage error, and GC
# actually runs early: under a large heap (-H50M) the GC count from
# +RTS -v -RTS with -g2M must be strictly higher than without -g.
# The count check also covers the assembly evaluator (WANT_ASM=1),
# whose allocation slow paths check gc_free_floor directly.
# Run from tests, with the compiler (and optional compiler flags) as arguments.
set -eu
root=$(cd .. && pwd)
cache=$(pwd)/.mhscache
compiler=$(cd "$(dirname "$1")" && pwd)/$(basename "$1")
shift
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT HUP INT TERM
cd "$work"
export MHSDIR="$root"

cat > Soft.hs <<'EOM'
module Soft(main) where
main :: IO ()
main = print (sum [ (i*i) `mod` 1000003 | i <- [1..200000] ])
EOM

"$compiler" "$@" -CR"$cache" -o "$work/soft-bin" Soft >/dev/null
out=$("$work/soft-bin" +RTS -g100000 -RTS)
test "$out" = "99863963591" || { echo "gc-soft: expected 99863963591, got: $out"; exit 1; }

nogc=$("$work/soft-bin" +RTS -H50M -v -RTS | awk '$2 == "GCs" {gsub(",", "", $1); print $1}')
withgc=$("$work/soft-bin" +RTS -H50M -g2M -v -RTS | awk '$2 == "GCs" {gsub(",", "", $1); print $1}')
test -n "$nogc" && test -n "$withgc" || { echo "gc-soft: could not parse GC count (nogc='$nogc' withgc='$withgc')"; exit 1; }
test "$withgc" -gt "$nogc" || { echo "gc-soft: -g2M did not run GC early (without -g: $nogc GCs, with -g: $withgc GCs)"; exit 1; }

echo "gc-soft: ok (GCs without -g: $nogc, with -g2M: $withgc)"
