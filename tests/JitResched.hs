-- Preemption, blocking IO, and exception handling across JIT frames.
-- Exercises on-demand C-stack checkpointing on resched() (self-loops,
-- case scrutinees, multi-arg functions, unboxed Int/Double saves, seq,
-- arity-0 CAFs, shared thunks, blocking takeMVar, try/catch, and a GC with
-- reductions while a function is suspended).
module JitResched(main) where
import Control.Concurrent
import Control.Exception
import Data.Bits((.&.))
import Data.IORef
import Mhs.Compile(compile)
import System.Mem(performGCWithReduction)

-- Self-loop (32-bit safe accumulator; 400000 iterations > 4 default slices).
sumMod :: Int -> Int -> Int
sumMod acc 0 = acc
sumMod acc n = let a = acc + (n .&. 7) in a `seq` sumMod a (n - 1)

nfib :: Int -> Int
nfib n = if n < 2 then 1 else nfib (n - 1) + nfib (n - 2) + 1

slowJust :: Int -> Maybe Int
slowJust n = Just (sumMod 0 n)

-- Case with a fresh scrutinee taking multiple slices (preempted repeatedly).
caseScrut :: Int -> Int
caseScrut n = case slowJust n of
  Nothing -> -1
  Just v  -> v + 1

-- Nested case scrutinees with live local slots across preemption.
nestedCase :: Int -> Int -> Int
nestedCase a b = case slowJust a of
  Nothing -> -1
  Just x  -> case slowJust b of
    Nothing -> -2
    Just y  -> x + y + a + b

-- 4-argument non-self-loop function (tests wrapping AP_0..AP_2 + ARG(redex)).
fourArg :: Int -> Int -> Int -> Int -> Int
fourArg a b c d =
  let x = a + 10
  in x `seq` case slowJust b of
       Nothing -> -1
       Just y  -> case slowJust c of
         Nothing -> -2
         Just z  -> x + y + z + d

-- Comparison with fresh operands (tests unboxed LHS C-stack save across preemption).
cmpCalls :: Int -> Int -> Int
cmpCalls a b = if sumMod 0 a < sumMod 0 b then 1 else 0

-- Unboxed Double arithmetic with saved LHS across slow RHS (D_INT64 bit preservation).
dblCalls :: Int -> Int -> Double
dblCalls a b = fromIntegral (sumMod 0 a) * 0.5 + fromIntegral (sumMod 0 b) * 0.25

-- Let binding whose RHS is forced by case.
letForce :: Int -> Int
letForce n = let v = slowJust n in case v of
  Nothing -> -1
  Just x  -> x + 2

-- seq on a slow expression (tests JSF_SAVED_STK).
seqCall :: Int -> Int
seqCall n = sumMod 0 n `seq` (n + 7)

-- seq inside unboxed arithmetic (tests both JSF_SAVED_STK and saved unboxed LHS).
seqInArith :: Int -> Int -> Int
seqInArith a b = sumMod 0 a + (sumMod 0 b `seq` b)

-- Self-loop forcing lazy thunks in a list.
sumLazy :: Int -> [Int] -> Int
sumLazy acc []     = acc
sumLazy acc (x:xs) = let a = acc + x in a `seq` sumLazy a xs

-- Non-tail recursion over a list of small Ints: x is held in a JN_DIRECT slot
-- across the recursive call while still referenced by its cons cell, so GC
-- during preemption turns x into D_IND -> intTable.
sumEven :: [Int] -> Int
sumEven []     = 0
sumEven (x:xs) = if x `rem` 2 == 0 then sumEven xs + x else sumEven xs

-- Virtual pointer (e.g. []) held live in a JIT slot across preemption.
virtSlot :: [Int] -> Int -> Int
virtSlot acc n = if sumMod 0 n > 0 then sum (1 : acc) else 0

-- Arity-0 CAF with slow scrutinee (tests arity-0 self clone and memoization).
cafVal :: Int
cafVal = case slowJust 300000 of
  Nothing -> -1
  Just v  -> v + 42

-- IO sequencing with side effects before and after blocking takeMVar.
ioStep :: IORef Int -> MVar Int -> IO Int
ioStep ref mv = do
  modifyIORef' ref (+ 1)
  x <- takeMVar mv
  modifyIORef' ref (+ 10)
  return (x + 100)

-- Exception caught across JIT frames after preemption.
catchAcross :: Int -> IO Int
catchAcross n = do
  r <- try (evaluate (sumMod 0 n + (if n > 0 then error "boom" else 0)))
  case r of
    Left (ErrorCall s) -> return (length s)
    Right v            -> return v

-- Catch wrapping blocking MVar + exception after resume.
catchBlocking :: IORef Int -> MVar Int -> IO Int
catchBlocking ref mv = do
  r <- try $ do
    modifyIORef' ref (+ 1)
    x <- takeMVar mv
    modifyIORef' ref (+ 10)
    if x < 0 then error "neg" else return (x + 200)
  case r of
    Left (ErrorCall s) -> return (length s)
    Right v            -> return v

spinner :: IORef Bool -> IO ()
spinner done = go
  where
    go :: IO ()
    go = do
      d <- readIORef done
      if d then return () else yield >> go

-- Does a GC with reductions each time it runs, i.e., while the other threads
-- are suspended.
gcSpinner :: IORef Bool -> IO ()
gcSpinner done = go
  where
    go :: IO ()
    go = do
      d <- readIORef done
      if d then return () else performGCWithReduction >> yield >> go

main :: IO ()
main = do
  done <- newIORef False
  _ <- forkIO (spinner done)
  let cSumMod   = compile sumMod
      cNfib     = compile nfib
      cCase     = compile caseScrut
      cNested   = compile nestedCase
      cFour     = compile fourArg
      cCmp      = compile cmpCalls
      cDbl      = compile dblCalls
      cLet      = compile letForce
      cSeq      = compile seqCall
      cSeqArith = compile seqInArith
      cSumLazy  = compile sumLazy
      cCaf      = compile cafVal
      cIoStep   = compile ioStep
      cCatch    = compile catchAcross
      cCatchBlk = compile catchBlocking

  print (cSumMod 0 400000)
  print (cCase 400000)
  print (cNested 250000 250000)
  print (cFour (sumMod 0 150000) 250000 250000 (sumMod 0 150000))
  print (cNfib 23)
  print (cCmp 300000 320000)
  print (cDbl 250000 250000)
  print (cLet 300000)
  print (cSeq 300000)
  print (cSeqArith 250000 250000)
  let lazyList = [ sumMod 0 20000 + i | i <- [1 .. 25] ]
  print (cSumLazy 0 lazyList)
  print (cCaf, cCaf)

  -- Two threads racing on the same shared JIT thunk.
  let shared = cCase 300000
  r1 <- newEmptyMVar
  r2 <- newEmptyMVar
  _ <- forkIO (evaluate shared >>= putMVar r1)
  _ <- forkIO (evaluate shared >>= putMVar r2)
  v1 <- takeMVar r1
  v2 <- takeMVar r2
  print (v1, v2)

  -- Repeated IO non-duplication across blocking takeMVar (5 rounds).
  ref <- newIORef (0 :: Int)
  mv  <- newEmptyMVar
  res <- newEmptyMVar
  _ <- forkIO $ do
    vs <- mapM (\_ -> cIoStep ref mv) [1 .. 5 :: Int]
    putMVar res (sum vs)
  mapM_ (\i -> threadDelay 2000 >> putMVar mv i) [1 .. 5 :: Int]
  v <- takeMVar res
  cnt <- readIORef ref
  print (v, cnt)

  -- Exception caught after preemption.
  print =<< cCatch 300000

  -- Blocking MVar + exception inside try/catch.
  ref2 <- newIORef (0 :: Int)
  mv2  <- newEmptyMVar
  res2 <- newEmptyMVar
  _ <- forkIO $ do
    a <- cCatchBlk ref2 mv2
    b <- cCatchBlk ref2 mv2
    putMVar res2 (a, b)
  threadDelay 2000 >> putMVar mv2 (-1)
  threadDelay 2000 >> putMVar mv2 7
  cb <- takeMVar res2
  cnt2 <- readIORef ref2
  print (cb, cnt2)

  -- GCs with reductions while multi-argument functions are suspended: what
  -- a continuation keeps must not be something that the GC reduces.
  let cSumEven = compile sumEven
      smallXs  = [ i `rem` 200 | i <- [1 .. 20000 :: Int] ]
  _ <- evaluate (foldr seq () smallXs)
  gcDone <- newIORef False
  _ <- forkIO (gcSpinner gcDone)
  print (cFour (sumMod 0 150000) 250000 250000 (sumMod 0 150000))
  print (cNested 250000 250000)
  print (cSumEven smallXs == sumEven smallXs)
  let cVirtSlot = compile virtSlot
  print (cVirtSlot [] 300000)
  writeIORef gcDone True

  writeIORef done True
  yield
  putStrLn "OK"
