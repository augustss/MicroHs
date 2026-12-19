-- Exporting both a class C and a same-named plain value m must
-- resolve m to the plain value, not to the class method.
module GatherAssoc(main) where

import AssocRe
import Prelude (IO, Int, (==), print)

main :: IO ()
main = print (m == 42)
