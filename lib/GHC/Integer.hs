{-# LANGUAGE MagicHash, UnboxedTuples #-}
module GHC.Integer(
  Integer,
  quotRemInteger,
  divModInteger,
  quotInteger,
  remInteger,
  divInteger,
  modInteger,
  plusInteger,
  minusInteger,
  timesInteger,
  negateInteger,
  absInteger,
  signumInteger,
  compareInteger,
  eqInteger,
  neqInteger,
  ltInteger,
  leInteger,
  gtInteger,
  geInteger,
  smallInteger,
  integerToInt,
  ) where
import GHC.Exts(Int#)

quotRemInteger :: Integer -> Integer -> (# Integer, Integer #)
quotRemInteger a b = case quotRem a b of (q, r) -> (# q, r #)

divModInteger :: Integer -> Integer -> (# Integer, Integer #)
divModInteger a b = case divMod a b of (q, r) -> (# q, r #)

quotInteger :: Integer -> Integer -> Integer
quotInteger = quot

remInteger :: Integer -> Integer -> Integer
remInteger = rem

divInteger :: Integer -> Integer -> Integer
divInteger = div

modInteger :: Integer -> Integer -> Integer
modInteger = mod

plusInteger :: Integer -> Integer -> Integer
plusInteger = (+)

minusInteger :: Integer -> Integer -> Integer
minusInteger = (-)

timesInteger :: Integer -> Integer -> Integer
timesInteger = (*)

negateInteger :: Integer -> Integer
negateInteger = negate

absInteger :: Integer -> Integer
absInteger = abs

signumInteger :: Integer -> Integer
signumInteger = signum

compareInteger :: Integer -> Integer -> Ordering
compareInteger = compare

eqInteger :: Integer -> Integer -> Bool
eqInteger = (==)

neqInteger :: Integer -> Integer -> Bool
neqInteger = (/=)

ltInteger :: Integer -> Integer -> Bool
ltInteger = (<)

leInteger :: Integer -> Integer -> Bool
leInteger = (<=)

gtInteger :: Integer -> Integer -> Bool
gtInteger = (>)

geInteger :: Integer -> Integer -> Bool
geInteger = (>=)

smallInteger :: Int# -> Integer
smallInteger = toInteger

integerToInt :: Integer -> Int#
integerToInt = fromInteger
