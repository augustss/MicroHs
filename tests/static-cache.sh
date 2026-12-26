#!/bin/sh
# Check that the static pointer table of a program has the static pointers
# of the modules the program imports, and nothing from other modules in the
# compilation cache.
# Run from tests, with the compiler (and optional compiler flags) as arguments.
set -eu
root=$(cd .. && pwd)
cache=$(pwd)/.mhscache
compiler=$(cd "$(dirname "$1")" && pwd)/$(basename "$1")
shift
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT HUP INT TERM
cd "$work"
if [ -f "$cache" ]; then cp "$cache" .mhscache; fi
export MHSDIR="$root"

cat > StaticShared.hs <<'EOM'
module StaticShared(shared) where
import Mhs.StaticPtr
shared :: StaticPtr Int
shared = static 1
EOM
# Only imported for its static pointers, nothing from it is used.
cat > StaticOnly.hs <<'EOM'
module StaticOnly() where
import Mhs.StaticPtr
only :: StaticPtr Int
only = static 2
EOM
cat > StaticClient.hs <<'EOM'
module StaticClient(main) where
import Data.List(sort)
import Mhs.StaticPtr
import StaticShared
client :: StaticPtr Int
client = static 3
main :: IO ()
main = mapM_ putStrLn (sort staticPtrNames) >> print (deRefStaticPtr client + deRefStaticPtr shared)
EOM
cat > StaticServer.hs <<'EOM'
module StaticServer(main) where
import Data.List(sort)
import Mhs.StaticPtr
import StaticOnly()
import StaticShared()
server :: StaticPtr Int
server = static 4
main :: IO ()
main = do
  mapM_ putStrLn (sort staticPtrNames)
  -- A pointer made by the client is found by its name.
  case unsafeLookupStaticPtr "StaticShared.shared$static0" of
    Just p  -> print (deRefStaticPtr p + deRefStaticPtr server :: Int)
    Nothing -> putStrLn "not found"
EOM

"$compiler" "$@" -C -r StaticClient > out
printf '%s\n' StaticClient.client\$static0 StaticShared.shared\$static0 4 | diff - out

# The cache now has StaticClient, it must not be in the server's table.
"$compiler" "$@" -C -r StaticServer > out
printf '%s\n' StaticOnly.only\$static0 StaticServer.server\$static0 StaticShared.shared\$static0 5 | diff - out
