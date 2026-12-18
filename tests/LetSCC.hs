-- An SCC pragma after `let` must not shift the layout column:
-- the bindings below still line up with the pragma.
module LetSCC(main) where

import Prelude (IO, Int, (+), print)

main :: IO ()
main = print (let {-# SCC x "foo" #-}
                  x = 1 :: Int
                  y = 2 in x + y)
