module Data.Integer_Type(
  Integer,
  _intToInteger, _wordToInteger, _int64ToInteger, _word64ToInteger,
  _integerToInt, _integerToWord, _integerToInt64, _integerToWord64,
  _integerToFloat, _integerToDouble,
  _floatToInteger, _doubleToInteger,
  ) where
import qualified Prelude()
import Primitives
import {-# SOURCE #-} Data.Typeable

data Integer  -- primitive type

_intToInteger :: Int -> Integer
_intToInteger = _primitive "itoz"

_wordToInteger :: Word -> Integer
_wordToInteger = _primitive "utoz"

_int64ToInteger :: Int64 -> Integer
_int64ToInteger = _primitive "Itoz"

_word64ToInteger :: Word64 -> Integer
_word64ToInteger = _primitive "Utoz"

_integerToInt :: Integer -> Int
_integerToInt = _primitive "ztoi"

_integerToWord :: Integer -> Word
_integerToWord = _primitive "ztoi"

_integerToInt64 :: Integer -> Int64
_integerToInt64 = _primitive "ztoI"

_integerToWord64 :: Integer -> Word64
_integerToWord64 = _primitive "ztoI"

_integerToFloat :: Integer -> Float
_integerToFloat = _primitive "ztof"

_integerToDouble :: Integer -> Double
_integerToDouble = _primitive "ztod"

_floatToInteger :: Float -> Integer
_floatToInteger = _primitive "ftoz"

_doubleToInteger :: Double -> Integer
_doubleToInteger = _primitive "dtoz"
