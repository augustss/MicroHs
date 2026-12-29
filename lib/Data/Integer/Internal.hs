-- This module implements the operations needed to support
-- the Integer type using runtime primitives.
module Data.Integer.Internal(
  Integer,
  zeroI, oneI, negOneI,
  eqI, neI, cmpI, ltI, leI, gtI, geI,
  addI, subI, mulI, quotI, remI, quotRemI, divI, modI, divModI, gcdI,
  negateI, absI,
  andI, orI, xorI,
  shiftLI, shiftRI,
  testBitI, popCountI,
  log2I,
  _intToInteger,
  _integerToFloat,
  _integerToDouble,
  _floatToInteger,
  _doubleToInteger,
  _integerToInt,
  _wordToInteger,
  ) where
import qualified Prelude()
import Primitives
import Data.Bool_Type
import Data.Integer_Type
import Data.Ordering_Type

addI :: Integer -> Integer -> Integer
addI = _primitive "z+"

subI :: Integer -> Integer -> Integer
subI = _primitive "z-"

mulI :: Integer -> Integer -> Integer
mulI = _primitive "z*"

negateI :: Integer -> Integer
negateI = _primitive "zneg"

absI :: Integer -> Integer
absI = _primitive "zabs"

gcdI :: Integer -> Integer -> Integer
gcdI = _primitive "zgcd"

quotI :: Integer -> Integer -> Integer
quotI = _primitive "zquot"

remI :: Integer -> Integer -> Integer
remI = _primitive "zrem"

divI :: Integer -> Integer -> Integer
divI = _primitive "zdiv"

modI :: Integer -> Integer -> Integer
modI = _primitive "zmod"

quotRemI :: Integer -> Integer -> (Integer, Integer)
quotRemI = _primitive "zquotRem"

divModI :: Integer -> Integer -> (Integer, Integer)
divModI = _primitive "zdivMod"

zeroI :: Integer
zeroI = _intToInteger (0::Int)

oneI :: Integer
oneI = _intToInteger (1::Int)

negOneI :: Integer
negOneI = _intToInteger (primIntNeg 1)

eqI :: Integer -> Integer -> Bool
eqI = _primitive "z=="

neI :: Integer -> Integer -> Bool
neI = _primitive "z/="

cmpI :: Integer -> Integer -> Ordering
cmpI = _primitive "zcmp"

ltI :: Integer -> Integer -> Bool
ltI = _primitive "z<"

leI :: Integer -> Integer -> Bool
leI = _primitive "z<="

gtI :: Integer -> Integer -> Bool
gtI = _primitive "z>"

geI :: Integer -> Integer -> Bool
geI = _primitive "z>="

andI :: Integer -> Integer -> Integer
andI = _primitive "zand"

orI :: Integer -> Integer -> Integer
orI = _primitive "zor"

xorI :: Integer -> Integer -> Integer
xorI = _primitive "zxor"

testBitI :: Integer -> Int -> Bool
testBitI = _primitive "ztstbit"

shiftLI :: Integer -> Int -> Integer
shiftLI = _primitive "zshl"

shiftRI :: Integer -> Int -> Integer
shiftRI = _primitive "zshr"

popCountI :: Integer -> Int
popCountI = _primitive "zpopcount"

log2I :: Integer -> Int
log2I = _primitive "zlog2"
