-- Copyright 2025-2026 Lennart Augustsson
-- See LICENSE file for full license.
module Data.Double(Double, doubleToInt, castWord64ToDouble, castDoubleToWord64) where
import qualified Prelude()              -- do not import Prelude
import Primitives
import Control.Error
import Data.Bits.Base
import Data.Bool
import Data.Char
import Data.Enum
import Data.Eq
import Data.Floating
import Data.Fractional
import Data.Function
import Data.Integer
import Data.Integer.Internal(_integerToDouble, _doubleToInteger, _wordToInteger, log2I)
import Data.Integral
import Data.List
import Data.Ord
import Data.Ratio
import Data.Real
import Data.RealFloat
import Data.RealFrac
import Data.Num
import Data.Word.Word64
import {-# SOURCE #-} Numeric.FormatFloat(showFloat)
import Numeric.Show(showSignedNeg)
import Text.Show

--
-- This is a floating point type that is a wide as the word width of the machine.
--

instance Num Double where
  (+)  = primDoubleAdd
  (-)  = primDoubleSub
  (*)  = primDoubleMul
  negate = primDoubleNeg
  abs x = if x < 0.0 then - x else x
  signum x =
    case compare x 0.0 of
      LT -> -1.0
      EQ ->  0.0
      GT ->  1.0
  fromInteger = _integerToDouble
  _fromInt = primDoubleFromInt
  _fromWord = primDoubleFromWord

instance Fractional Double where
  (/) = primDoubleDiv
  fromRational x
    | d <= 0    = fromInteger n / fromInteger d   -- Infinity, NaN, -0.0
    | n < 0     = - toNearest (negate n)
    | n == 0    = 0
    | otherwise = toNearest n
    where
      n = numerator x
      d = denominator x
      -- a/d rounded to nearest, ties to even (a, d > 0).  Pick e so that
      -- the quotient a/(d*2^e) has 53 bits (fewer for subnormals), divide
      -- exactly, and round on the remainder.
      toNearest a =
        let ratio k = if k < 0 then (a `shiftL` negate k, d) else (a, d `shiftL` k)
            big k = case ratio k of (a', d') -> a' >= d' `shiftL` 52
            e0 = log2I a - log2I d - 52       -- quotient is in (2^51, 2^53)
            e = max (-1074) (if big e0 then e0 else e0 - 1)
            (a', d') = ratio e
            (q, r) = quotRem a' d'
            q' = case compare (2*r) d' of
                   LT -> q
                   GT -> q + 1
                   EQ -> if even q then q else q + 1
        in  scaleFloat64 e (fromInteger q')

instance Eq Double where
  (==) = primDoubleEQ
  (/=) = primDoubleNE

instance Ord Double where
  (<)  = primDoubleLT
  (<=) = primDoubleLE
  (>)  = primDoubleGT
  (>=) = primDoubleGE

instance Show Double where
  showsPrec = showSignedNeg (\ x -> x < 0 || isNegZeroFloat64 x) showFloat

{- in Text.Read.Internal
instance Read Double where
  readsPrec _ = readSigned $ \ r -> [ (primDoubleRead s, t) | (s@(c:_), t) <- lex r, isDigit c ]
-}

instance Enum Double where
  succ x = x + 1
  pred x = x - 1
  toEnum n = fromIntegral n
  fromEnum = primDoubleToInt
  -- NOTE: this intentionally differs from the Haskell Report.
  -- Use fractionalEnumFrom etc. to get the Report behavior.
  enumFrom = numericEnumFrom
  enumFromThen = numericEnumFromThen
  enumFromTo = numericEnumFromTo
  enumFromThenTo = numericEnumFromThenTo

instance Real Double where
  toRational x | isNaN x = rationalNaN
               | isInfinite x = if x < 0 then -rationalInfinity else rationalInfinity
               | isNegativeZero x = rationalNegativeZero
               | otherwise =
    case decodeFloat x of
      (m, e) -> toRational m * 2^^e

instance RealFrac Double where
  properFraction =
    let tr = fromInteger . _doubleToInteger
    in  \ x ->
          let n = tr x
          in  primSeq n (n, x `primDoubleSub` (primDoubleTrunc x `primDoubleAdd` 0.0))
  truncate = fromInteger . _doubleToInteger
  floor    = (fromInteger . _doubleToInteger) . primDoubleFloor
  ceiling  = (fromInteger . _doubleToInteger) . primDoubleCeil
  round    = (fromInteger . _doubleToInteger) . primDoubleRint

instance Floating Double where
  pi     = 3.141592653589793
  log  x = clog x
  exp  x = cexp x
  sqrt x = csqrt x
  sin  x = csin x
  cos  x = ccos x
  tan  x = ctan x
  asin x = casin x
  acos x = cacos x
  atan x = catan x
  (**) x y = cpow x y

foreign import ccall unsafe "log"  clog  :: Double -> Double
foreign import ccall unsafe "exp"  cexp  :: Double -> Double
foreign import ccall unsafe "sqrt" csqrt :: Double -> Double
foreign import ccall unsafe "sin"  csin  :: Double -> Double
foreign import ccall unsafe "cos"  ccos  :: Double -> Double
foreign import ccall unsafe "tan"  ctan  :: Double -> Double
foreign import ccall unsafe "asin" casin :: Double -> Double
foreign import ccall unsafe "acos" cacos :: Double -> Double
foreign import ccall unsafe "atan" catan :: Double -> Double
foreign import ccall unsafe "atan2" catan2 :: Double -> Double -> Double
foreign import ccall unsafe "scalbn" cscalbn :: Double -> Int -> Double
foreign import ccall unsafe "pow"  cpow  :: Double -> Double -> Double

-- Assumes 32/64 bit floats
instance RealFloat Double where
  floatRadix     _ = 2
  floatDigits    _ = 53
  floatRange     _ = (-1021,1024)
  decodeFloat      = decodeFloat64
  encodeFloat      = encodeFloat64
  isNaN            = isNaNFloat64
  isInfinite       = isInfFloat64
  isDenormalized   = isDenFloat64
  isNegativeZero   = isNegZeroFloat64
  isIEEE         _ = True
  atan2 x y        = catan2 x y
  scaleFloat       = scaleFloat64

decodeFloat64 :: Double -> (Integer, Int)
decodeFloat64 x =
  let xw   = primWord64FromDoubleRaw x
      sign =  xw .&. 0x8000000000000000
      expn = (xw .&. 0x7fffffffffffffff) `shiftR` 52
      mant =  xw .&. 0x000fffffffffffff
      neg  = if sign /= 0 then negate else id
      -- Haskell promises that the mantissa is normalized
      adjDenorm m e | abs m < (1 `shiftL` 52) = adjDenorm (2 * m) (e - 1)
                    | otherwise = (m, e)
  in  if expn == 0 then
        -- denormalized or 0
        if mant == 0 then
          (0, 0)  -- 0
        else
          adjDenorm (neg (_word64ToInteger mant)) (-1074)  -- denormalized
      else if expn == 0x7ff then
        -- infinity or NaN
        --(0, 0)
        error "decodeFloat64: inf or NaN"
      else
        -- ordinary number, add hidden bit
        -- mant is offset-1023, and assumes scaled mantissa (thus -52)
        (neg (_word64ToInteger (mant .|. 0x0010000000000000)),
         primWordToInt (primWord64ToWord expn) - 1023 - 52)

isNaNFloat64 :: Double -> Bool
isNaNFloat64 x =
  let xw   = primWord64FromDoubleRaw x
      expn = (xw .&. 0x7fffffffffffffff) `shiftR` 52
      mant =  xw .&. 0x000fffffffffffff
  in  expn == 0x7ff && mant /= 0

isInfFloat64 :: Double -> Bool
isInfFloat64 x =
  let xw   = primWord64FromDoubleRaw x
      expn = (xw .&. 0x7fffffffffffffff) `shiftR` 52
      mant =  xw .&. 0x000fffffffffffff
  in  expn == 0x7ff && mant == 0

isDenFloat64 :: Double -> Bool
isDenFloat64 x =
  let xw   = primWord64FromDoubleRaw x
      expn = (xw .&. 0x7fffffffffffffff) `shiftR` 52
      mant =  xw .&. 0x000fffffffffffff
  in  expn == 0 && mant /= 0

isNegZeroFloat64 :: Double -> Bool
isNegZeroFloat64 x =
  primWord64FromDoubleRaw x == 0x8000000000000000

scaleFloat64 :: Int -> Double -> Double
scaleFloat64 n x = cscalbn x n

encodeFloat64 :: Integer -> Int -> Double
encodeFloat64 mant expn = scaleFloat64 expn (fromInteger mant)

doubleToInt :: Double -> Int
doubleToInt = primDoubleToInt

castWord64ToDouble :: Word64 -> Double
castWord64ToDouble = primWord64ToDoubleRaw

castDoubleToWord64 :: Double -> Word64
castDoubleToWord64 = primWord64FromDoubleRaw
