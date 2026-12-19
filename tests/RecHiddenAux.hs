-- Auxiliary module for RecUpdHidden: exports the type R and its
-- selectors, but not the constructor.
module RecHiddenAux(R, val, tag, mkR) where

data R a = R { val :: a, tag :: Int }

mkR :: R Int
mkR = R { val = 1, tag = 7 }
