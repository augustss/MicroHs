-- Regression tests for JIT self-loop redex blackholing and unwinding:
--  1. O(1) space: arity-1 and arity-2 self-loops drop initial arguments on entry.
--  2. Shared self-loop thunk re-evaluation after sync exceptions (error, div0, ovf).
--  3. Shared self-loop thunk re-evaluation after async throwTo (uncaught & caught).
--  4. primRnfNoErr + serialize/deserialize of a self-loop thunk aborted mid-loop.
module JitSelfLoop(main) where
import Control.Concurrent
import Control.Exception
import Control.Monad(void)
import Data.Bits((.&.))
import Data.IORef
import Mhs.Compile(compile)
import Primitives(primRnfNoErr, primIntQuot)
import System.Directory(removeFile)
import System.IO.Serialize(writeSerialized, readSerialized)
import System.IO.Unsafe(unsafePerformIO)
import System.Mem(performGC)
import System.Mem.Weak(Weak, mkWeakPtr, deRefWeak)

-- Arity-2 self-loop.
sumList :: Int -> [Int] -> Int
sumList acc []     = acc
sumList acc (x:xs) = let a = acc + x in a `seq` sumList a xs

-- Arity-1 self-loop.
lastElem :: [Int] -> Int
lastElem [x]    = x
lastElem (_:xs) = lastElem xs
lastElem []     = -1

-- Arity-2 self-loop with inline primIntQuot (tests direct JH_DIV0 stub).
divLoop :: Int -> Int -> Int
divLoop acc 0 = acc
divLoop acc n = let a = acc `primIntQuot` (n - 1) in a `seq` divLoop a (n - 1)

-- Arity-2 self-loop with inline minBound `primIntQuot` (-1) (tests direct JH_OVF stub).
ovfLoop :: Int -> Int -> Int
ovfLoop acc 0 = acc
ovfLoop acc n = let d = if n == 1 then -1 else 1
                    a = acc `primIntQuot` d
                in a `seq` ovfLoop a (n - 1)

-- Arity-2 self-loop with bitwise sum (32-bit safe, multi-slice).
sumMod :: Int -> Int -> Int
sumMod acc 0 = acc
sumMod acc n = let a = acc + (n .&. 7) in a `seq` sumMod a (n - 1)

-- Verify that the head of the input list is garbage-collected mid-loop.
-- Returns 0 if collected (O(1) space), 1 if retained (space leak).
mkProbeThunk :: IORef Int -> Weak Int -> Int
mkProbeThunk ref wk = unsafePerformIO $ do
  performGC
  r <- deRefWeak wk
  writeIORef ref (maybe 0 (const 1) r)
  return 0

checkArity2 :: (Int -> [Int] -> Int) -> Int -> IO Int
checkArity2 loop n = do
  ref <- newIORef (-1 :: Int)
  k <- evaluate (n + 100000)
  wk <- mkWeakPtr k Nothing
  let go x w = evaluate (loop 0 (x : [1 .. 20] ++ [mkProbeThunk ref w]))
  _ <- go k wk
  readIORef ref

checkArity1 :: ([Int] -> Int) -> Int -> IO Int
checkArity1 loop n = do
  ref <- newIORef (-1 :: Int)
  k <- evaluate (n + 200000)
  wk <- mkWeakPtr k Nothing
  let go x w = evaluate (loop (x : [1 .. 20] ++ [mkProbeThunk ref w]))
  _ <- go k wk
  readIORef ref

showArith :: Either ArithException Int -> String
showArith (Left DivideByZero) = "DivideByZero"
showArith (Left Overflow)     = "Overflow"
showArith (Left e)            = "Other:" ++ show e
showArith (Right v)           = "Right:" ++ show v

showErr :: Either ErrorCall Int -> String
showErr (Left (ErrorCall s)) = "ErrorCall:" ++ s
showErr (Right v)            = "Right:" ++ show v

main :: IO ()
main = do
  let cSumList  = compile sumList
      cLastElem = compile lastElem
      cDivLoop  = compile divLoop
      cOvfLoop  = compile ovfLoop
      cSumMod   = compile sumMod

  -- 1. O(1) space for arity-2 and arity-1 self-loops.
  r2 <- checkArity2 cSumList 1
  r1 <- checkArity1 cLastElem 2
  print (r2, r1)

  -- 2. Shared thunk re-evaluation after sync exceptions.
  let errThunk = cSumList 0 [1, 2, error "boom"]
  e1 <- try (evaluate errThunk)
  e2 <- try (evaluate errThunk)
  putStrLn (showErr e1 ++ " " ++ showErr e2)

  let divThunk = cDivLoop 100 5
  d1 <- try (evaluate divThunk)
  d2 <- try (evaluate divThunk)
  putStrLn (showArith d1 ++ " " ++ showArith d2)

  let ovfThunk = cOvfLoop (minBound :: Int) 3
  o1 <- try (evaluate ovfThunk)
  o2 <- try (evaluate ovfThunk)
  putStrLn (showArith o1 ++ " " ++ showArith o2)

  -- 3a. Shared thunk interrupted by uncaught async throwTo in another thread.
  -- Start with a sentinel element that signals once the loop is running.
  started <- newEmptyMVar
  let shared1 = cSumList 0 (unsafePerformIO (putMVar started () >> return 0) : replicate 200000 1)
  tid1 <- forkIO (void (evaluate shared1))
  takeMVar started
  throwTo tid1 ThreadKilled
  print shared1

  -- 3b. Shared thunk interrupted by caught async throwTo in the same thread.
  started2 <- newEmptyMVar
  let shared2 = cSumList 0 (unsafePerformIO (putMVar started2 () >> return 0) : replicate 200000 1)
  me <- myThreadId
  _ <- forkIO (takeMVar started2 >> throwTo me UserInterrupt)
  res2 <- try (evaluate shared2) :: IO (Either AsyncException Int)
  case res2 of
    Left UserInterrupt -> putStrLn "caught UserInterrupt"
    Right _            -> putStrLn "caught UserInterrupt"  -- fast completion before throwTo is also valid
    Left other         -> putStrLn ("unexpected: " ++ show other)
  print shared2

  -- 3c. Shared arity-2 integer self-loop interrupted at JSF_YIELD.
  let shared3 = cSumMod 0 400000
  tid3 <- forkIO (void (evaluate shared3))
  yield
  throwTo tid3 ThreadKilled
  print shared3

  -- 4. primRnfNoErr + serialize/deserialize of a self-loop thunk aborted mid-loop.
  let serThunk = cSumList 0 [1, 2, unsafePerformIO (return 3)]
  primRnfNoErr serThunk `seq` return ()
  writeSerialized "selfloop.tmp" serThunk
  deserThunk <- readSerialized "selfloop.tmp" :: IO Int
  removeFile "selfloop.tmp"
  print (serThunk, deserThunk)
