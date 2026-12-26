#!/bin/sh
# Check that formatting an uncaught exception (die_exn / exn_msg) keeps the
# dying thread at runq.mq_head so displayException can safely run
# unsafePerformIO actions such as errnoToIOError (allocaBytes -> mask ->
# getMaskingState) without dereferencing a NULL runq.mq_head.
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

cat > DieExn.hs <<'EOM'
module DieExn(main) where
import Control.Concurrent (threadDelay)
import Control.Exception (mask_)
import System.Directory (removeFile)
import System.Environment (getArgs)
import System.IO.Unsafe (unsafePerformIO)
import System.Mem (performGC)
import System.Mem.Weak (mkWeak)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["errno"] -> removeFile (workMissing "errno")
    ["mask"]  -> error (unsafePerformIO (mask_ (return "masked-boom")))
    ["finalizer"] -> do
      let k = [1 .. 10 :: Int]
      _ <- mkWeak k () (Just (removeFile (workMissing "finalizer")))
      performGC
      threadDelay 50000
      putStrLn "done"
    _ -> error "bad arg"
  where
    workMissing tag = "/no/such/path/mhs-die-exn-" ++ tag
EOM

"$compiler" "$@" -CR"$cache" -o "$work/die-bin" DieExn >/dev/null

# 1. Uncaught throwErrno* (removeFile) on main thread must exit 1, not SIGSEGV.
set +e
"$work/die-bin" errno >out1 2>err1
rc1=$?
"$work/die-bin" mask >out2 2>err2
rc2=$?
"$work/die-bin" finalizer >out3 2>err3
rc3=$?
set -e

test "$rc1" -eq 1 || { echo "die-exn(errno): expected rc=1, got $rc1"; cat err1; exit 1; }
grep -q "removeFile" err1 || { echo "die-exn(errno): missing removeFile in stderr:"; cat err1; exit 1; }

test "$rc2" -eq 1 || { echo "die-exn(mask): expected rc=1, got $rc2"; cat err2; exit 1; }
grep -q "masked-boom" err2 || { echo "die-exn(mask): missing masked-boom in stderr:"; cat err2; exit 1; }

test "$rc3" -eq 0 || { echo "die-exn(finalizer): expected rc=0, got $rc3"; cat err3; exit 1; }
grep -q "done" out3 || { echo "die-exn(finalizer): missing done in stdout:"; cat out3; exit 1; }
grep -q "Uncaught child exception:.*removeFile" err3 || { echo "die-exn(finalizer): missing child exception in stderr:"; cat err3; exit 1; }

echo "die-exn: ok"
