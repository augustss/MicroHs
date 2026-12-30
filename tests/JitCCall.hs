-- Regression tests for direct unsafe C calls from the JIT (IO.performIO (^foo ...)):
--  1. 1-arg and 2-arg Double/Float math (including mixed FP + 32-bit int: scalbn/scalbnf).
--  2. Standalone compiled FFI wrapper (tests jc_min_work bypass for direct FFI).
--  3. Nested arithmetic around direct C calls (unboxed args & results, C-stack saves).
--  4. 0-arg C call and Ptr-arg C call (strlen via unsafePerformIO).
--  5. Preemption (resched) while evaluating the 2nd arg of a 2-arg direct C call.
--  6. Exception while evaluating an arg of a 2-arg direct C call.
--  7. primRnfNoErr abort (doing_rnf check) inside both direct function and self-loop.
module JitCCall(main) where
import Control.Concurrent
import Control.Exception
import Data.Bits((.&.))
import Data.IORef
import Foreign.C.String(withCString, CString)
import Foreign.C.Types(CSize)
import Mhs.Compile(compile)
import Primitives(primRnfNoErr)
import System.IO.Unsafe(unsafePerformIO)

foreign import ccall unsafe "strlen" c_strlen :: CString -> CSize

-- Check float/double equality within tolerance.
nearD :: Double -> Double -> Bool
nearD a b = abs (a - b) < 1e-12

nearF :: Float -> Float -> Bool
nearF a b = abs (a - b) < 1e-5

-- 1-arg & nested Double math.
sinCos2 :: Double -> Double
sinCos2 x = let s = sin x; c = cos x in s * s + c * c

mathD :: Double -> Double
mathD x = log (exp (sqrt (x * x))) + tan (atan x) + asin (sin 0.5) + acos (cos 0.5)

-- 2-arg Double math: atan2 ("ddd"), pow ("ddd"), scalbn ("ddi").
mathD2 :: Double -> Double -> Int -> Double
mathD2 y x e = atan2 y x + (x ** 2.5) + scaleFloat e (y + 0.5)

-- 1-arg & 2-arg Float math: sinf/cosf/atan2f/powf/scalbnf.
mathF :: Float -> Float -> Int -> Float
mathF y x e = sin y * sin y + cos y * cos y + atan2 y x + (x ** 2.0) + scaleFloat e 1.5

-- Pure Ptr-arg C call (strlen :: CString -> CSize, sig "Ip").
strLenPure :: CString -> Int
strLenPure p = fromIntegral (c_strlen p) + 1

-- Multi-slice self-loop for forcing preemption during arg evaluation.
sumMod :: Int -> Int -> Int
sumMod acc 0 = acc
sumMod acc n = let a = acc + (n .&. 7) in a `seq` sumMod a (n - 1)

-- 2-arg direct C call where both args are slow (tests C-stack checkpoint across resched).
slowAtan2 :: Int -> Int -> Double
slowAtan2 a b = atan2 (fromIntegral (sumMod 0 a) * 1e-6) (fromIntegral (sumMod 0 b) * 1e-6)

-- 2-arg direct C call where 2nd arg may throw.
divAtan2 :: Double -> Double -> Double
divAtan2 x y = atan2 (x + 1.0) y

-- Direct C call inside a self-loop (tests primRnfNoErr + self-loop redex restore).
sumSin :: Double -> [Double] -> Double
sumSin acc []     = acc
sumSin acc (x:xs) = let a = acc + sin x in a `seq` sumSin a xs

spinner :: IORef Bool -> IO ()
spinner done = go
  where go = readIORef done >>= \ d -> if d then return () else yield >> go

main :: IO ()
main = do
  -- Warm up Floating/RealFloat/Num dictionary selectors before calling compile,
  -- so the extracted graphs contain the concrete primops and FFI nodes directly.
  _ <- evaluate (sinCos2 0.5 + mathD 1.0 + mathD2 1.0 2.0 1 + realToFrac (mathF 1.0 2.0 1)
                 + slowAtan2 1 1 + divAtan2 1.0 1.0 + sumSin 0.0 [0.5])
  _ <- withCString "x" (evaluate . strLenPure)

  let cSin      = compile (sin :: Double -> Double)
      cSinCos2  = compile sinCos2
      cMathD    = compile mathD
      cMathD2   = compile mathD2
      cMathF    = compile mathF
      cStrLen   = compile strLenPure
      cSlowAtan = compile slowAtan2
      cDivAtan  = compile divAtan2
      cSumSin   = compile sumSin

  -- 1 & 2. Standalone and nested Double math.
  print (nearD (cSin 0.7) (sin 0.7))
  print (nearD (cSinCos2 1.234) 1.0)
  print (nearD (cMathD 2.5) (2.5 + 2.5 + 0.5 + 0.5))

  -- 2-arg Double (atan2, **, scaleFloat/scalbn including negative shift!).
  print (nearD (cMathD2 1.0 4.0 3) (atan2 1.0 4.0 + 32.0 + 12.0))
  print (nearD (cMathD2 1.0 4.0 (-2)) (atan2 1.0 4.0 + 32.0 + 0.375))

  -- 3. Float math (sinf, cosf, atan2f, powf, scalbnf).
  print (nearF (cMathF 1.0 3.0 2) (1.0 + atan2 1.0 3.0 + 9.0 + 6.0))
  print (nearF (cMathF 1.0 3.0 (-1)) (1.0 + atan2 1.0 3.0 + 9.0 + 0.75))

  -- 4. Ptr-arg C call (strlen).
  l <- withCString "hello, jit!" (evaluate . cStrLen)
  print l

  -- 5. Preemption while evaluating 2nd arg of 2-arg direct C call.
  done <- newIORef False
  _ <- forkIO (spinner done)
  let rSlow = cSlowAtan 250000 300000
      rExp  = atan2 (fromIntegral (sumMod 0 250000) * 1e-6)
                    (fromIntegral (sumMod 0 300000) * 1e-6)
  print (nearD rSlow rExp)
  writeIORef done True

  -- 6. Exception in 2nd arg of 2-arg direct C call (shared thunk re-evaluated).
  let errThunk = cDivAtan 2.0 (error "arg2")
  e1 <- try (evaluate errThunk) :: IO (Either ErrorCall Double)
  e2 <- try (evaluate errThunk) :: IO (Either ErrorCall Double)
  print (either (\ (ErrorCall s) -> s) show e1, either (\ (ErrorCall s) -> s) show e2)

  -- 7. primRnfNoErr on direct C call (standalone and inside self-loop).
  let rnfDirect = cSinCos2 0.5
  primRnfNoErr rnfDirect `seq` print (nearD rnfDirect 1.0)
  let rnfLoop = cSumSin 0.0 [0.0, 0.5, 1.0]
  primRnfNoErr rnfLoop `seq` print (nearD rnfLoop (sin 0.5 + sin 1.0))
