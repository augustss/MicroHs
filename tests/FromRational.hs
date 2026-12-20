module FromRational(main) where
import Data.Ratio

-- Is y the correctly rounded (to nearest, ties to even) value of x > 0?
rounded :: RealFloat a => a -> Rational -> Bool
rounded y x =
  let p = floatDigits y
      (lo, hi) = floatRange y
      minE = lo - p
      maxE = hi - p
      (m0, e0) = decodeFloat y
      sh = if e0 < minE && m0 /= 0 then minE - e0 else 0
      m = m0 `quot` (2 ^ sh)
      e = if m0 == 0 then minE else e0 + sh
      b = 2 ^ (p - 1)
      ulp k = if k >= 0 then 2 ^ k else 1 % (2 ^ negate k) :: Rational
      v = fromInteger m * ulp e
      down = if m == b && e > minE then ulp (e - 2) else ulp (e - 1)
      top = 2 ^ hi - ulp (maxE - 1)
  in  if isInfinite y then x >= top
      else if m == 0 then x <= ulp (minE - 1)
      else let l = v - down
               h = if m == 2 * b - 1 && e == maxE then top else v + ulp (e - 1)
           in  l <= x && x <= h && ((x /= l && x /= h) || even m)

next :: Integer -> Integer
next s = (s * 6364136223846793005 + 1442695040888963407) `mod` (2 ^ (64::Int))

-- Random Rationals of widely varying size, and exact or near ties.
inputs :: Int -> Integer -> [Rational]
inputs 0 _ = []
inputs k s =
  let s1 = next s; s2 = next s1; s3 = next s2
      nb = s1 `mod` 1200; db = s2 `mod` 1200
      n = 1 + (s3 * 2 ^ (nb `div` 2) + s1) `mod` (2 ^ nb)
      d = 1 + (s2 * 2 ^ (db `div` 2) + s3) `mod` (2 ^ db)
      t = (2 * (s3 `mod` (2 ^ (54::Int))) + 1) % 2 ^ (s1 `mod` 1200)  -- odd/2^k: often a tie
      r = n % d
  in  r : t : t + 1 % (2 ^ (1300::Int)) : t - 1 % (2 ^ (1300::Int)) : inputs (k - 1) s3

check :: RealFloat a => (Rational -> a) -> [Rational] -> [(Rational, a)]
check f xs = [ (x, y) | x <- xs, let y = f x, not (rounded y x && f (negate x) == negate y) ]

main :: IO ()
main = do
  print (read "6.111447E-22" :: Double)
  print (fromRational (6111447 / 10^(28::Int)) :: Double)
  print (read "2.2250738585072014e-308" :: Double)
  print (fromRational 9007199254740993 :: Double)
  print (fromRational 9007199254740995 :: Double)
  print (fromRational (9007199254740993 + 1/1000) :: Double)
  print (fromRational (9007199254740995 - 1/1000) :: Double)
  print (read "0.1" :: Double)
  print (fromRational (1/3) :: Double)
  print (fromRational (2/3) :: Double)
  print (fromRational (-(2/3)) :: Double)
  print (read "-6.111447E-22" :: Double)
  print (read "-0.0" :: Double)
  print (isNegativeZero (read "-0.0" :: Double))
  print (isNegativeZero (fromRational (-(1 / 2^(2000::Int))) :: Double))
  print (read "2.225073858507201e-308" :: Double)
  print (read "5e-324" :: Double)
  print (read "3e-324" :: Double)
  print (read "2e-324" :: Double)
  print (fromRational (1 / 2^(1075::Int)) :: Double)
  print (fromRational (3 / 2^(1076::Int)) :: Double)
  print (read "1.7976931348623157e308" :: Double)
  print (read "1.8e308" :: Double)
  print (read "6.111447E-22" :: Float)
  print (fromRational 16777217 :: Float)
  print (fromRational 16777219 :: Float)
  print (fromRational (1/3) :: Float)
  print (read "1.0e-45" :: Float)
  print (read "1.1754942e-38" :: Float)
  print (read "3.4028235e38" :: Float)
  print (read "3.5e38" :: Float)
  print (read "0.1" :: Float)
  let xs = inputs 125 42
  print (take 1 (check (fromRational :: Rational -> Double) xs))
  print (take 1 (check (fromRational :: Rational -> Float) xs))
