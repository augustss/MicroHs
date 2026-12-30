# Known Bugs

## An MVar loses its content when two threads force the same lazy value

- **Introduced by:** `12f88949` (direct MVar handoff, `src/runtime/eval.c:4325-4337`), exposed widely by `de7500a7` (`withMVarH` in `lib/System/IO/Internal.hs:39`, since every `Handle` operation takes an `MVar`).
- **Status:** Open (present since v0.17.5.0).

### Mechanism

MicroHs does not blackhole thunks against concurrent evaluation by multiple threads. When two threads force the same unevaluated thunk and that thunk performs a `takeMVar` (for example via `unsafePerformIO`, `Debug.Trace.trace`, or any `Handle` operation using `withMVarH`):

1. **Lost MVar content & type confusion:** Both threads can block on the same `takeMVar` redex inside the shared thunk. The first thread acquires the MVar value and finishes evaluating the thunk, overwriting the thunk with its result. Its `putMVar` then performs a direct handoff of the value to the second thread (storing it in the second thread's handoff slot) and leaves the MVar empty. When the second thread resumes, it re-enters from the top, finds the thunk already evaluated, and never consumes the handed-off value. The MVar is left permanently empty (causing subsequent operations to deadlock with `blocked MVar`), and the unconsumed value remains in the second thread's handoff slot — its next `takeMVar` (even on an MVar of a completely different type) will return that stale value, causing runtime type confusion (e.g. `ERR: CASE: no CONSTR`).
2. **Masking state leak:** In the same way, `withMVarH` (`lib/System/IO/Internal.hs:39`) can have one thread execute the `mask` step while another thread executes the `restore` step when a shared thunk is evaluated concurrently. The first thread remains permanently masked, so `killThread` on it hangs.

### Reproducer (`Trace4`)

A lazy table whose elements call `Debug.Trace.trace` (which writes to `stderr` via `withMVarH`), forced concurrently by two worker threads while `main` also writes to `stderr`, deadlocks with `blocked MVar`:

```haskell
module Trace4(main) where
import Control.Concurrent
import Control.Exception
import Control.Monad
import Debug.Trace
import System.IO

table :: [Int]
table = [ trace ("computing " ++ show i) (i * i) | i <- [0 .. 999] ]

main :: IO ()
main = do
  ds <- replicateM 2 newEmptyMVar
  forM_ ds $ \ d -> forkIO $ do
    forM_ [0 .. 999] $ \ i -> evaluate (table !! i)
    putMVar d ()
  forM_ [1 .. 2000 :: Int] $ \ i -> hPutStrLn stderr ("main " ++ show i)
  mapM_ takeMVar ds
  hPutStrLn stderr "all done"
  putStrLn "all done"
```

## Deep recursion segfaults when `-K` is raised

- **Introduced by:** `cd45b05c` (assembly evaluator `src/runtime/eval_arm64.S` / `src/runtime/eval_x86_64.S`).
- **Status:** Open (present since v0.18.0.0).

### Mechanism

The assembly evaluator evaluates strict operands recursively with `bl L_evala` / `call L_evala`, consuming the OS C stack in lockstep with the MicroHs node stack. Only the node stack limit (`-K`) is checked; raising `-K` does not enlarge the C stack. Deep non-tail recursion (e.g. `sumR (x:xs) = x + sumR xs` over 400,000 elements) hits `ERR: stack overflow` at the default `-K`, and when `-K` is raised as suggested in `doc/MicroHs.md`, it overflows the C stack and dies with `SIGSEGV` without a diagnostic. The C evaluator (`bin/cmhs`) handles the same recursion with `-K5M`. Child engines (`Mhs.Engine`) crash the same way even at default `-K` due to the smaller pthread C stack (typically 1 MB on macOS).

### Reproducer (`Ovf`)

```haskell
module Ovf(main) where
import System.Environment

sumR :: [Int] -> Int
sumR []     = 0
sumR (x:xs) = x + sumR xs

main :: IO ()
main = do
  [a] <- getArgs
  print (sumR [1 .. read a])
```

Running `./Ovf 400000 +RTS -K5M -RTS` segfaults (expected: `80000200000`).
