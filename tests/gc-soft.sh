#!/bin/sh
# Check the -g soft GC limit flag: a garbage-allocating program run
# with a small soft limit (so collections happen long before the
# heap is full) still produces the correct result, and -g is
# accepted inside +RTS ... -RTS instead of being a usage error.
# Run from tests, with the compiler (and optional compiler flags) as arguments.
set -eu
root=$(cd .. && pwd)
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

"$compiler" "$@" -o "$work/soft-bin" Soft >/dev/null
out=$("$work/soft-bin" +RTS -g100000 -RTS)
test "$out" = "99863963591" || { echo "gc-soft: expected 99863963591, got: $out"; exit 1; }

echo "gc-soft: ok"
