-- Copyright 2023-2026 Lennart Augustsson
-- See LICENSE file for full license.
module Data.Integral(module Data.Integral) where
import qualified Prelude()              -- do not import Prelude
import Primitives
import Control.Error
import Data.Bool
import Data.Enum_Class
import Data.Eq
import Data.Function((.), const, flip, id, seq)
import Data.Integer_Type
import Data.Num
import Data.Ord
import Data.Real
import {-# SOURCE #-} Data.Typeable

infixl 7 `quot`,`rem`
infixl 7 `div`,`mod`

-- XXX Importing Data.Enum causes an import cycle.
--     I don't really see the point of Enum as a superclass.
class (Real a, Enum a) => Integral a where
  quot      :: a -> a -> a
  rem       :: a -> a -> a
  div       :: a -> a -> a
  mod       :: a -> a -> a
  quotRem   :: a -> a -> (a, a)
  divMod    :: a -> a -> (a, a)
  toInteger :: a -> Integer
  -- Used by fromIntegral to avoid going through Integer.
  -- Must be the same as fromInteger . toInteger.
  _fromIntegral :: forall b . Num b => a -> b
  -- Used by gcd to allow specialization (e.g., mpz_gcd for Integer).
  _gcd      :: a -> a -> a

  n `quot` d       =  q  where (q,r) = quotRem n d
  n `rem` d        =  r  where (q,r) = quotRem n d
  n `div` d        =  q  where (q,r) = divMod n d
  n `mod` d        =  r  where (q,r) = divMod n d
  divMod n d       =  if signum r == negate (signum d) then (q - 1, r + d) else qr
                        where qr@(q,r) = quotRem n d
  quotRem n d      = (quot n d, rem n d)
  _fromIntegral    = fromInteger . toInteger
  _gcd x y         =  gcd' (abs x) (abs y)
                        where gcd' a b = if b == 0 then a else gcd' b (a `rem` b)

gcd :: forall a . (Integral a) => a -> a -> a
gcd = _gcd

lcm :: forall a . (Integral a) => a -> a -> a
lcm x y =
  if x == 0 || y == 0 then
    0
  else
    abs ((x `quot` gcd x y) * y)

even :: forall a . (Integral a) => a -> Bool
even n = n `rem` 2 == 0

odd :: forall a . (Integral a) => a -> Bool
odd n = not (even n)

infixr 8 ^
(^) :: forall a b . (Num a, Integral b) => a -> b -> a
(^) = flip pow
  where
    -- Exponent first so partial application to small constant exponents
    -- (via C/C' combinator reductions) specializes directly to x*x / (x*x)*x
    -- even when the exponent defaults to Integer.
    pow :: b -> a -> a
    pow y0
      | y0 < 0    = const (error "Data.Integral.^: negative exponent")
      | y0 == 0   = const 1
      | y0 == 1   = id
      | y0 == 2   = \ x -> x * x
      | y0 == 3   = \ x -> (x * x) * x
      | otherwise = \ x0 -> f x0 y0

    -- f : x0 ^ y0 == x ^ y
    f :: a -> b -> a
    f x y = x `seq`
      if even y then f (x * x) (y `quot` 2)
      else if y == 1 then x
      else g (x * x) (y `quot` 2) x

    -- g : x0 ^ y0 == (x ^ y) * z
    g :: a -> b -> a -> a
    g x y z = x `seq` z `seq`
      if even y then g (x * x) (y `quot` 2) z
      else if y == 1 then x * z
      else g (x * x) (y `quot` 2) (x * z)

fromIntegral :: forall a b . (Integral a, Num b) => a -> b
fromIntegral = _fromIntegral
