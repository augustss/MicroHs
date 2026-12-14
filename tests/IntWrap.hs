module IntWrap(main) where
import Data.Int(Int8, Int16, Int32)

-- Wrapping Num arithmetic/conversions for the fixed-width ints, and
-- abs (including abs minBound, which wraps back to minBound).
main :: IO ()
main = do
  print (abs (-5 :: Int8), abs (minBound :: Int8), (100 + 100 :: Int8), (fromInteger 200 :: Int8))
  print (abs (-5 :: Int16), abs (minBound :: Int16), (30000 + 30000 :: Int16), (fromInteger 40000 :: Int16))
  print (abs (-5 :: Int32), abs (minBound :: Int32), (2000000000 + 2000000000 :: Int32), (fromInteger 3000000000 :: Int32))
