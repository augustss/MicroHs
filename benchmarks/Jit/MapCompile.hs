-- Timing of the JIT compilers on the insert and lookup of two maps:
-- how long a compilation takes, and how much faster the compiled function is.
-- Run it with ../jit.sh, which makes a table for all the functions and both
-- compilers; the results are in ../../AsmEval.md.
--
--   JitMapCompile FUNCTION COMPILER [RUNS [COMPILES]]
--
-- FUNCTION: WordMap.insert, WordMap.lookup, IdentMap.insert, IdentMap.lookup
-- COMPILER: c (Mhs.CompileC, the compiler in the runtime, jit.c) or
--           hs (Mhs.Compile, the same compiler in Haskell)
-- RUNS:     the number of timed runs of the work, default 5
-- COMPILES: the number of compilations after the first, default 200 for c
--           and 20 for hs
--
-- The work is 100000 inserts into an empty map, or 1000000 lookups in a map
-- with 100000 keys.  It is done
--   1. once, untimed.  The JIT compiles the graph of the function as it is,
--      and only what has been evaluated is code, so the function must have
--      been used enough for all its normal code paths to have run;
--   2. RUNS times with the function as it is, i.e., interpreted;
--   3. RUNS times with the compiled function.
-- The function is compiled between 2 and 3: once, timed on its own, and then
-- COMPILES times more, timed together.  The first compilation is the slower
-- one, and it is the one that counts, since a function is compiled once.
--
-- It prints: the function, the compiler, the time of the first compilation,
-- the average time of the following ones, the best time of the interpreted
-- runs, the best time of the compiled runs (all in ms), and the speedup.
--
-- Each measurement must be a process of its own: the first compilation with
-- Mhs.Compile also evaluates parts of the compiler, and running compiled code
-- evaluates more of the graph of the function.
module Jit.MapCompile(main) where
import Control.Exception(evaluate)
import Control.Monad
import Data.Maybe(fromMaybe)
import qualified Mhs.Compile as H
import qualified Mhs.CompileC as C
import qualified Mhs.WordMap as W
import MicroHs.Ident(Ident, mkIdent)
import qualified MicroHs.IdentMap as I
import Numeric(showFFloat)
import Primitives(primRnfErr)
import System.CPUTime
import System.Environment
import System.IO

nKeys :: Int
nKeys = 100000

-- The numbers 0 .. nKeys-1, scrambled.
scrambled :: [Int]
scrambled = [ (i * 7919) `rem` nKeys | i <- [0 .. nKeys - 1] ]

-- Evaluate completely.  (Not primRnfNoErr, which silently gives up where the
-- evaluation calls C, as the Integer literals in Mhs.WordMap do.)
force :: a -> IO ()
force a = evaluate (primRnfErr a)

-- Run an action, and return its CPU time in ms.
timed :: IO a -> IO (a, Double)
timed io = do
  t0 <- getCPUTime
  a <- io
  t1 <- getCPUTime
  return (a, fromIntegral (t1 - t0) / 1.0e9)

-- Insert all the keys.
insAll :: (k -> Int -> m -> m) -> m -> [k] -> m
insAll ins = go 0
  where go i m ks = case ks of
          [] -> m
          k : ks' -> let m' = ins k i m in m' `seq` go (i + 1) m' ks'

-- Look up all the keys rounds times, and add what is found.
lookAll :: (k -> m -> Maybe Int) -> m -> Int -> [k] -> Int
lookAll look m rounds ks0 = go rounds 0 ks0
  where go r acc ks = acc `seq` case ks of
          [] -> if r <= 1 then acc else go (r - 1) acc ks0
          k : ks' -> case look k m of
                       Just v  -> go r (acc + v) ks'
                       Nothing -> go r acc ks'

-- A new thunk for each i.  An expression that does not depend on the number
-- of the run is evaluated once, and then shared by all the runs.
fresh :: Int -> a -> a
fresh i a = i `seq` a

padR :: Int -> String -> String
padR n s = s ++ replicate (n - length s) ' '

padL :: Int -> String -> String
padL n s = replicate (n - length s) ' ' ++ s

ms :: Double -> String
ms t = padL 10 (showFFloat (Just 3) t "")

bench :: String -> String -> Int -> Int -> f -> (f -> Int -> IO Int) -> IO ()
bench name compiler nRuns nCompiles f work = do
  r0 <- work f 0
  r0 `seq` return ()
  ri <- mapM (timed . work f) [1 .. nRuns]
  let compile i = case compiler of
                    "hs" -> H.compileIO (fresh i f)
                    "c"  -> C.compileIO (fresh i f)
                    _    -> error "the compiler is c or hs"
  (f', tFirst) <- timed (compile 0)
  (_, tMore) <- timed (mapM_ compile [1 .. nCompiles])
  rc <- mapM (timed . work f') [1 .. nRuns]
  when (any ((/= r0) . fst) (ri ++ rc)) $
    error "the compiled function gives another result"
  let best = minimum . map snd
      more = if nCompiles == 0 then "" else ms (tMore / fromIntegral nCompiles)
      runs = if nRuns == 0 then "" else
             ms (best ri) ++ ms (best rc) ++ padL 8 (showFFloat (Just 2) (best ri / best rc) "x")
  putStrLn (padR 16 name ++ padR 3 compiler ++ ms tFirst ++ padL 10 more ++ runs)
  hFlush stdout

main :: IO ()
main = do
  args <- getArgs
  (name, compiler, rest) <-
    case args of
      n : c : r | length r <= 2 -> return (n, c, map read r)
      _ -> error "usage: JitMapCompile FUNCTION c|hs [RUNS [COMPILES]]"
  let nRuns = case rest of { r : _ -> r; _ -> 5 }
      nCompiles = case rest of { [_, n] -> n; _ -> if compiler == "c" then 200 else 20 }
      run :: f -> (f -> Int -> IO Int) -> IO ()
      run = bench name compiler nRuns nCompiles
      wkeys = map fromIntegral scrambled :: [Word]
      ikeys = map (\ k -> mkIdent ("x" ++ show k)) scrambled :: [Ident]
  force wkeys
  force ikeys
  case name of
    "WordMap.insert" ->
      run W.insert $ \ ins i -> do
        let m = insAll ins (fresh i W.empty) wkeys
        force m
        return (fromMaybe 0 (W.lookup 4711 m))
    "WordMap.lookup" -> do
      let m = insAll W.insert W.empty wkeys
      force m
      run W.lookup $ \ look i -> evaluate (lookAll look m (fresh i 10) wkeys)
    "IdentMap.insert" ->
      run I.insert $ \ ins i -> do
        let m = insAll ins (fresh i I.empty) ikeys
        force m
        return (I.size m)
    "IdentMap.lookup" -> do
      let m = insAll I.insert I.empty ikeys
      force m
      run I.lookup $ \ look i -> evaluate (lookAll look m (fresh i 10) ikeys)
    _ -> error ("unknown function " ++ name)
