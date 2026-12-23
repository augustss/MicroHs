-- Copyright 2023-2026 Lennart Augustsson
-- See LICENSE file for full license.
module Data.Num(module Data.Num) where
import qualified Prelude()              -- do not import Prelude
import Primitives
import Data.Integer_Type
import {-# SOURCE #-} Data.Typeable

infixl 6 +,-
infixl 7 *

class Num a where
  (+) :: a -> a -> a
  (-) :: a -> a -> a
  (*) :: a -> a -> a
  negate :: a -> a
  abs :: a -> a
  signum :: a -> a
  fromInteger :: Integer -> a
  -- Used by fromIntegral to avoid going through Integer.
  -- Must be the same as fromInteger . _intToInteger / _wordToInteger.
  _fromInt :: Int -> a
  _fromWord :: Word -> a
  negate x = 0 - x
  x - y = x + negate y
  _fromInt i = fromInteger (_intToInteger i)
  _fromWord w = fromInteger (_wordToInteger w)

subtract :: forall a . Num a => a -> a -> a
subtract x y = y - x
