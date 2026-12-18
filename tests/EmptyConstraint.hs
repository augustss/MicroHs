-- The empty constraint `() :: Constraint` kind-checks.
module EmptyConstraint(main) where

import Prelude (IO, Int, print)

type C = (() :: Constraint)

f :: C => Int -> Int
f x = x

main :: IO ()
main = print (f 42)
