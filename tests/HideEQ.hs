-- Hiding a bare uppercase name hides the data constructor, even when
-- the constructor belongs to a differently named type (Ordering.EQ).
module HideEQ(main) where

import Prelude hiding (EQ)

data Cond = EQ | NE deriving (Eq, Show)

main :: IO ()
main = print (EQ, NE, EQ == NE)
