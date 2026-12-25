module PrimChain(main) where
import Data.Int
import qualified Data.ByteString.Char8 as B

-- Comparisons with NaN and -0.0
cmps :: Ord a => [a -> a -> Bool]
cmps = [(==), (/=), (<), (<=), (>), (>=)]

ds :: [Double]
ds = [0/0, -0.0, 0, 1]

fs :: [Float]
fs = [0/0, -0.0, 0, 1]

-- Long chains of lazy Double, Float, Int64 and ByteString operations
-- must not overflow the C stack.
main :: IO ()
main = do
  mapM_ (\ f -> print [f x y | x <- ds, y <- ds]) cmps
  mapM_ (\ f -> print [f x y | x <- fs, y <- fs]) cmps
  print (map negate ds, map negate fs)
  print (foldr (-) 0 [1 .. 10000 :: Double])
  print (foldl (-) 0 [1 .. 10000 :: Double])
  print (foldr (\ x r -> negate (x - r)) 0 [1 .. 10000 :: Double])
  print (maximum [1 .. 10000 :: Double])
  print (foldr (-) 0 [1 .. 10000 :: Float])
  print (foldr (-) 0 [1 .. 10000 :: Int64])
  print (foldl (-) 0 [1 .. 10000 :: Int64])
  print (B.length (mconcat (replicate 4000 (B.pack "ab"))))
  print (B.length (foldl B.append B.empty (replicate 4000 (B.pack "ab"))))
