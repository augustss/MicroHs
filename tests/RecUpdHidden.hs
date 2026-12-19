-- Regression test: updating a polymorphic record whose
-- constructor is not in scope.  The update goes through
-- dsUpdateCase, which must emit fully qualified constructors
-- (EQVar) so it typechecks without the constructor in scope.
module RecUpdHidden(main) where

import RecHiddenAux(R, val, tag, mkR)

main :: IO ()
main = print (val r, tag r)
  where
    r = mkR { val = 42 }
