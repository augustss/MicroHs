#!/bin/sh
# Check that -XNoImplicitPrelude applies only to the top module:
# with a cold cache, lib dependencies (Data.ZipList, Data.List) must
# still compile, while names the top module does not import from
# Prelude stay undefined there.
# Run from tests, with the compiler (and optional compiler flags) as arguments.
set -eu
root=$(cd .. && pwd)
compiler=$(cd "$(dirname "$1")" && pwd)/$(basename "$1")
shift
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT HUP INT TERM
cd "$work"
export MHSDIR="$root"

cat > ColdImp.hs <<'EOM'
module ColdImp(main) where

import Prelude (IO, print, Show(..))
import Data.ZipList (ZipList(..))
import Data.List (sort)

main :: IO ()
main = print (sort [3, 1, 2], ZipList [4, 5])
EOM

# No .mhscache in this directory: lib modules compile from source.
out=$("$compiler" "$@" -XNoImplicitPrelude ColdImp -r)
test "$out" = "([1,2,3],ZipList {getZipList = [4,5]})"

# The flag still takes effect in the top module itself: 'map' is not
# imported there, so it must be undefined.
cat > ColdImpBad.hs <<'EOM'
module ColdImpBad(main) where

import Prelude (IO, print)

main :: IO ()
main = print (map (+ (1 :: Int)) [1])
EOM
if "$compiler" "$@" -XNoImplicitPrelude -C"$work/bad.mhscache" ColdImpBad -r 2>bad.err; then
  echo "expected undefined 'map' in top module under -XNoImplicitPrelude" >&2
  exit 1
fi
grep -q "undefined.*map\|map" bad.err || { cat bad.err >&2; exit 1; }
echo "noimpprelude-cold ok"
