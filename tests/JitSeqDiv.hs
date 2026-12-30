-- Regression tests for JIT WHNF seq fast path (JB_SEQ_DIRECT / JB_SEQ_EVAL)
-- and safe constant-divisor JP_DIV unboxing (jc_boxed_safe_arith).
module JitSeqDiv(main) where
import Control.Concurrent
import Control.Exception
import Data.Int(Int64)
import Data.IORef
import Data.Word(Word64)
import Foreign.Ptr(nullPtr)
import Mhs.Compile(compile)
import Primitives(primIntQuot, primIntRem, primInt64Quot, primInt64Rem,
                  primWordQuot, primWordRem, primWord64Quot, primWord64Rem,
                  primRnfNoErr)
import System.IO.Unsafe(unsafePerformIO)
import Unsafe.Coerce(unsafeCoerce)

data Any

toAny :: forall a . a -> Any
toAny = unsafeCoerce

data T3 = T3 Int Int Int deriving (Show)

-- Self-loop with JB_SEQ_DIRECT on a polymorphic value x and an Int counter n.
seqDirectLoop :: Any -> Int -> Int -> Int
seqDirectLoop x acc n = x `seq` if n <= 0 then acc else seqDirectLoop x (acc + 1) (n - 1)

-- Non-loop function with JB_SEQ_EVAL (param, not JN_DIRECT).
seqEvalFn :: Any -> Int -> Int
seqEvalFn x n = x `seq` (n + 1)

-- Force a 3-field constructor (non-compact) in a self-loop via JB_SEQ_DIRECT.
t3Loop :: T3 -> Int -> Int
t3Loop t 0 = case t of T3 a b c -> a + b + c
t3Loop t n = t `seq` t3Loop (if n == 5 then T3 n (n + 1) (n + 2) else t) (n - 1)

-- Safe constant-divisor division in non-tail (constructor / self-loop) position.
divLoopInt :: Int -> Int -> Int
divLoopInt acc 0 = acc
divLoopInt acc n =
  let a = acc + (n `primIntRem` 2) + (n `primIntQuot` (-2)) + (n `primIntRem` (-1))
  in a `seq` divLoopInt a (n - 1)

divPairInt :: Int -> (Int, Int)
divPairInt x = x `seq` (x `primIntQuot` 2, x `primIntRem` (-1))

divPairInt64 :: Int64 -> (Int64, Int64)
divPairInt64 x = x `seq` (x `primInt64Quot` (-2), x `primInt64Rem` (-1))

divPairWord :: Word -> (Word, Word)
divPairWord x = x `seq` (x `primWordQuot` 2, x `primWordRem` maxBound)

divPairWord64 :: Word64 -> (Word64, Word64)
divPairWord64 x = x `seq` (x `primWord64Quot` 2, x `primWord64Rem` maxBound)

-- Negative tests: unsafe divisors MUST stay lazy (not computed eagerly when unused).
lazyDiv0 :: Bool -> Int -> Int
lazyDiv0 use x = x `seq`
  let q = x `primIntQuot` 0
      r = x `primIntRem` 0
  in if use then q + r else x + 1

lazyOvfInt :: Bool -> Int -> Int
lazyOvfInt use x = x `seq`
  let q = x `primIntQuot` (-1)
  in if use then q else x + 1

lazyOvfInt64 :: Bool -> Int64 -> Int64
lazyOvfInt64 use x = x `seq`
  let q = x `primInt64Quot` (-1)
  in if use then q else x + 1

-- Unevaluated dividend with safe divisor MUST stay lazy when unused.
lazyDividend :: Bool -> Int -> Int
lazyDividend use x =
  let q = x `primIntQuot` 2
  in if use then q else 42

-- Slow-path seq with concurrency (resched during JB_SEQ_DIRECT).
spin :: Int -> Int
spin 0 = 99
spin n = n `seq` spin (n - 1)

checkExn :: forall a . Show a => IO a -> IO String
checkExn act = do
  r <- try (act >>= evaluate) :: IO (Either SomeException a)
  return $ case r of
    Left _  -> "EXN"
    Right v -> "OK:" ++ show v

main :: IO ()
main = do
  let cSeqDir = compile seqDirectLoop
      cSeqEv  = compile seqEvalFn
      cT3     = compile t3Loop
      cDivL   = compile divLoopInt
      cDivI   = compile divPairInt
      cDivI64 = compile divPairInt64
      cDivW   = compile divPairWord
      cDivW64 = compile divPairWord64
      cLazy0  = compile lazyDiv0
      cLazyO  = compile lazyOvfInt
      cLazyO64 = compile lazyOvfInt64
      cLazyD  = compile lazyDividend
      cSpin   = compile spin

  -- 1. WHNF seq fast path on virtual constructors, functions, compact2, payload data nodes.
  mv <- newMVar (7 :: Int)
  let pairVal = (1 :: Int, 2 :: Int)
      listVal = [1 :: Int, 2]
      dblVal  = 3.5 :: Double
      fltVal  = 2.5 :: Float
      i64Val  = 99 :: Int64
  pairVal `seq` listVal `seq` dblVal `seq` fltVal `seq` i64Val `seq` return ()
  let r1 = cSeqDir (toAny True) 0 5
         + cSeqDir (toAny ([] :: [Int])) 0 5
         + cSeqDir (toAny ()) 0 5
         + cSeqDir (toAny ((+) :: Int -> Int -> Int)) 0 5
         + cSeqDir (toAny pairVal) 0 5
         + cSeqDir (toAny listVal) 0 5
         + cSeqDir (toAny (42 :: Int)) 0 5
         + cSeqDir (toAny i64Val) 0 5
         + cSeqDir (toAny dblVal) 0 5
         + cSeqDir (toAny fltVal) 0 5
         + cSeqDir (toAny nullPtr) 0 5
         + cSeqDir (toAny mv) 0 5
         + cSeqDir (toAny cSpin) 0 5
  print r1

  -- 2. JB_SEQ_EVAL on WHNF and non-WHNF (AP, D_IND, error).
  let r2 = cSeqEv (toAny True) 1 + cSeqEv (toAny pairVal) 1 + cSeqEv (toAny (42 :: Int)) 1
         + cSeqEv (toAny (1 + 2 :: Int)) 1 + cSeqEv (toAny (T3 1 2 3)) 1 + cSeqEv (toAny cSpin) 1
  print r2

  -- 3. Non-WHNF slow paths: AP thunk, D_IND to WHNF, D_IND to error, 3-field constructor.
  let indOk  = id (123 :: Int)
      indErr = id (error "ind-boom" :: Int)
  print (cSeqDir (toAny indOk) 0 5)
  print (cT3 (T3 1 2 3) 10)
  putStrLn =<< checkExn (return (cSeqDir (toAny (error "ap-boom" :: Int)) 0 5))
  putStrLn =<< checkExn (return (cSeqDir (toAny indErr) 0 5))
  putStrLn =<< checkExn (return (cSeqEv (toAny (error "ev-boom" :: Int)) 5))
  putStrLn =<< checkExn (return (cSeqEv (toAny indErr) 5))

  -- 4. primRnfNoErr must still abort when seq hits unsafePerformIO thunk.
  ref <- newIORef (0 :: Int)
  let ioThunk = unsafePerformIO (writeIORef ref 1 >> return (10 :: Int))
      rnfVal  = cSeqDir (toAny ioThunk) 0 3
  _ <- evaluate (primRnfNoErr rnfVal)
  print =<< readIORef ref

  -- 5. Preemption / resched during JB_SEQ_DIRECT slow path.
  done <- newEmptyMVar
  _ <- forkIO (evaluate (cSeqDir (toAny (cSpin 200000)) 0 4) >>= putMVar done)
  _ <- evaluate (cSpin 50000)
  print =<< takeMVar done

  -- 6. Safe constant-divisor JP_DIV positive cases (Int, Int64, Word, Word64).
  print (cDivL 0 100)
  print (cDivI minBound == (minBound `quot` 2, 0))
  print (cDivI (-7))
  print (cDivI64 minBound)
  print (cDivI64 (-7))
  print (cDivW maxBound == (maxBound `quot` 2, 0))
  print (cDivW 15)
  print (cDivW64 maxBound)
  print (cDivW64 15)

  -- 7. Unsafe divisors / unevaluated dividend must stay lazy when unused, and raise when forced.
  print (cLazy0 False 10)
  print (cLazyO False minBound == minBound + 1)
  print (cLazyO64 False minBound)
  print (cLazyD False (error "unused-dividend"))
  putStrLn =<< checkExn (return (cLazy0 True 10))
  putStrLn =<< checkExn (return (cLazyO True minBound))
  putStrLn =<< checkExn (return (cLazyO64 True minBound))
  putStrLn =<< checkExn (return (cLazyD True (error "used-dividend")))
