-- Equations of one binding separated by `;` stay one binding.
module SemiEqns(main) where

import Prelude (IO, Int, (+), print)

f :: Int -> Int
f 0 = 0;
f n = n

main :: IO ()
main = print (f 0 + f 5)
