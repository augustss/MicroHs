{-# LANGUAGE BangPatterns #-}
module RealFrac(main) where
import Control.Exception
import Data.Int
import Data.Word
import Mhs.Reflect
import System.Mem(performGCWithReduction)

refRat :: Real a => a -> Rational
refRat x = if x == 0 then 0 else toRational x

dblVals :: [Double]
dblVals =
  [ 0.0, -0.0
  , 5e-324, -5e-324, 1e-300, -1e-300
  , 0.25, -0.25, 0.49999999999999994, -0.49999999999999994
  , 0.5, -0.5, 0.5000000000000001, -0.5000000000000001
  , 0.75, -0.75, 1.0, -1.0, 1.25, -1.25, 1.5, -1.5, 1.75, -1.75
  , 2.0, -2.0, 2.5, -2.5, 3.0, -3.0, 3.5, -3.5, 4.5, -4.5
  , 127.5, -128.5, 255.5, -255.5, 1000000.5, -1000000.5
  , 4503599627370494.5, -4503599627370494.5
  , 4503599627370495.5, -4503599627370495.5
  , 4503599627370496.0, -4503599627370496.0
  , 1e15, -1e15, 1e18, -1e18
  ]

fltVals :: [Float]
fltVals =
  [ 0.0, -0.0
  , 1e-45, -1e-45, 1e-30, -1e-30
  , 0.25, -0.25, 0.49999997, -0.49999997
  , 0.5, -0.5, 0.50000006, -0.50000006
  , 0.75, -0.75, 1.0, -1.0, 1.5, -1.5, 2.5, -2.5, 3.5, -3.5, 4.5, -4.5
  , 127.5, -128.5, 255.5, -255.5
  , 8388606.5, -8388606.5, 8388607.5, -8388607.5
  , 8388608.0, -8388608.0
  , 1e10, -1e10, 1e15, -1e15
  ]

checkVals :: forall a . (RealFloat a, Enum a, Show a) => String -> [a] -> [a] -> IO ()
checkVals label xs huge = do
  let minI = toInteger (minBound :: Int)
      maxI = toInteger (maxBound :: Int)
      check x =
        let r  = refRat x
            rt = truncate r :: Integer
            rf = floor    r :: Integer
            rc = ceiling  r :: Integer
            rr = round    r :: Integer
            fitsInt = rf >= minI && rc <= maxI
            (ni, fi) = properFraction x :: (Int, a)
            (nz, fz) = properFraction x :: (Integer, a)
            okInt = not fitsInt || (
                 ((truncate x :: Int)   == fromInteger rt)
              && ((floor    x :: Int)   == fromInteger rf)
              && ((ceiling  x :: Int)   == fromInteger rc)
              && ((round    x :: Int)   == fromInteger rr)
              && ((truncate x :: Word8) == fromInteger rt)
              && ((round    x :: Word8) == fromInteger rr)
              && ((truncate x :: Int32) == fromInteger rt)
              && (fromEnum x == (fromInteger rt :: Int))
              && ni == fromInteger rt && fi == fz
              && (not (isNegativeZero x) || isNegativeZero fi))
            ok = (truncate x == rt) && (floor x == rf) && (ceiling x == rc) && (round x == rr)
              && okInt
              && ((truncate x :: Int64) == fromInteger rt)
              && ((floor    x :: Int64) == fromInteger rf)
              && ((ceiling  x :: Int64) == fromInteger rc)
              && ((round    x :: Int64) == fromInteger rr)
              && nz == rt
              && fz == x - fromInteger rt
              && (not (isNegativeZero x) || isNegativeZero fz)
        in if ok then [] else [show x]
      bad = concatMap check xs
      badH = [ show x | x <- huge,
               let r = refRat x
                   rt = truncate r :: Integer
                   rf = floor    r :: Integer
                   rc = ceiling  r :: Integer
                   rr = round    r :: Integer,
               truncate x /= rt ||
               floor    x /= rf ||
               ceiling  x /= rc ||
               round    x /= rr ||
               properFraction x /= (rt, 0) ||
               (truncate x :: Int)    /= fromInteger rt ||
               (truncate x :: Word)   /= fromInteger rt ||
               (truncate x :: Int64)  /= fromInteger rt ||
               (truncate x :: Word64) /= fromInteger rt ||
               (floor    x :: Word)   /= fromInteger rf ||
               (ceiling  x :: Word)   /= fromInteger rc ||
               (round    x :: Word)   /= fromInteger rr ||
               fromEnum x /= (fromInteger rt :: Int) ]
  putStrLn $ label ++ ": " ++ show (bad, badH)

tTruncD :: Double -> Int
tTruncD = truncate
tFloorD :: Double -> Int
tFloorD = floor
tCeilD :: Double -> Int
tCeilD = ceiling
tRoundD :: Double -> Int
tRoundD = round
tTruncF :: Float -> Int
tTruncF = truncate
tTruncD64 :: Double -> Int64
tTruncD64 = truncate
tTruncDW8 :: Double -> Word8
tTruncDW8 = truncate
tFromI64D :: Int64 -> Double
tFromI64D = fromIntegral
tFromW64D :: Word64 -> Double
tFromW64D = fromIntegral
tFromI64I :: Int64 -> Int
tFromI64I = fromIntegral
tFromII64 :: Int -> Int64
tFromII64 = fromIntegral

dblIntVals :: [Double]
dblIntVals = filter (\ x -> abs x <= fromIntegral (maxBound :: Int) / 2) dblVals

fltIntVals :: [Float]
fltIntVals = filter (\ x -> abs x <= fromIntegral (maxBound :: Int) / 2) fltVals

hotSum :: Int -> Int -> Int
hotSum 0 !acc = acc
hotSum n !acc =
  let !a = sum [ (truncate x :: Int) + floor x + ceiling x + round x + fst (properFraction x) | x <- dblIntVals ]
      !b = sum [ (truncate x :: Int) + floor x + ceiling x + round x + fst (properFraction x) | x <- fltIntVals ]
  in  hotSum (n - 1) (acc + a + b)

main :: IO ()
main = do
  -- Warm up reflected functions first so dictionary selections reduce before GC/JIT
  print (tTruncD 3.5, tFloorD 3.5, tCeilD 3.5, tRoundD 3.5, tTruncF 3.5, tTruncD64 3.5, tTruncDW8 3.5)
  print (tFromI64D 5, tFromW64D 5, tFromI64I 5, tFromII64 5)
  let hugeD = [9223372036854775808.0, -9223372036854775808.0, 1.5e19, -1.5e19, 1e20, -1e20, 1e30, -1e30, 1e100, -1e100]
      hugeF = [9223372036854775808.0, -9223372036854775808.0, 1.5e19, -1.5e19, 1e20, -1e20, 1e30, -1e30]
  checkVals "Double before GC" dblVals hugeD
  checkVals "Float before GC"  fltVals hugeF
  performGCWithReduction
  performGCWithReduction
  checkVals "Double after GC" dblVals hugeD
  checkVals "Float after GC"  fltVals hugeF
  let sh name f = reflect f >>= \p -> putStrLn (name ++ ": " ++ ppProg p)
  sh "truncD"   tTruncD
  sh "floorD"   tFloorD
  sh "ceilD"    tCeilD
  sh "roundD"   tRoundD
  sh "truncF"   tTruncF
  sh "truncD64" tTruncD64
  sh "truncDW8" tTruncDW8
  sh "fromI64D" tFromI64D
  sh "fromW64D" tFromW64D
  sh "fromI64I" tFromI64I
  sh "fromII64" tFromII64
  r1 <- try (evaluate (truncate (1/0 :: Double) :: Integer)) :: IO (Either ArithException Integer)
  r2 <- try (evaluate (floor    (0/0 :: Double) :: Integer)) :: IO (Either ArithException Integer)
  r3 <- try (evaluate (tTruncD  (1/0)))                      :: IO (Either ArithException Int)
  r4 <- try (evaluate (tFloorD  (0/0)))                      :: IO (Either ArithException Int)
  r5 <- try (evaluate (tTruncF  (-(1/0))))                   :: IO (Either ArithException Int)
  r6 <- try (evaluate (tTruncD64 (0/0)))                     :: IO (Either ArithException Int64)
  print (r1, r2, r3, r4, r5, r6)
  let !h1 = hotSum 1 0
      !h2 = hotSum 50 0
  print (h2 == 50 * h1)
