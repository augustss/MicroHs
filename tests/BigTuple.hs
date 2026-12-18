-- A 16-constraint context needs tuples bigger than the old
-- maxTuple of 15.
module BigTuple(main) where

import Prelude (IO, Int, Show(..), print)

data B16 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15 a16
  = B16 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15 a16
  deriving (Show)

main :: IO ()
main = print (B16 (1 :: Int) (2 :: Int) (3 :: Int) (4 :: Int) (5 :: Int) (6 :: Int) (7 :: Int) (8 :: Int) (9 :: Int) (10 :: Int) (11 :: Int) (12 :: Int) (13 :: Int) (14 :: Int) (15 :: Int) (16 :: Int))
