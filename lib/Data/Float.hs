-- Copyright 2025-2026 Lennart Augustsson
-- See LICENSE file for full license.
module Data.Float(Float, floatToDouble, doubleToFloat, castWord32ToFloat, castFloatToWord32) where
import qualified Prelude()              -- do not import Prelude
import Primitives
import Control.Error
import Data.Bits.Base
import Data.Bool
import Data.Char
import Data.Double(Double)
import Data.Enum
import Data.Eq
import Data.Floating
import Data.Fractional
import Data.Function
import Data.Integer
import Data.Integer.Internal(_integerToFloat, _floatToInteger, _wordToInteger, log2I)
import Data.Integral
import Data.List
import Data.Ord
import Data.Ratio
import Data.Real
import Data.RealFloat
import Data.RealFrac
import Data.Num
import Data.Word.Word
import Data.Word.Word32
import {-# SOURCE #-} Numeric.FormatFloat(showFloat)
import Numeric.Show(showSignedNeg)
import Text.Show

instance Num Float where
  (+)  = primFloatAdd
  (-)  = primFloatSub
  (*)  = primFloatMul
  negate = primFloatNeg
  abs x = if x < 0.0 then - x else x
  signum x =
    case compare x 0.0 of
      LT -> -1.0
      EQ ->  0.0
      GT ->  1.0
  fromInteger = _integerToFloat
  _fromInt = primFloatFromInt
  _fromWord = primFloatFromWord

instance Fractional Float where
  (/) = primFloatDiv
  fromRational x
    | d <= 0    = fromInteger n / fromInteger d   -- Infinity, NaN, -0.0
    | n < 0     = - toNearest (negate n)
    | n == 0    = 0
    | otherwise = toNearest n
    where
      n = numerator x
      d = denominator x
      -- a/d rounded to nearest, ties to even (a, d > 0).  Pick e so that
      -- the quotient a/(d*2^e) has 24 bits (fewer for subnormals), divide
      -- exactly, and round on the remainder.
      toNearest a =
        let ratio k = if k < 0 then (a `shiftL` negate k, d) else (a, d `shiftL` k)
            big k = case ratio k of (a', d') -> a' >= d' `shiftL` 23
            e0 = log2I a - log2I d - 23       -- quotient is in (2^22, 2^24)
            e = max (-149) (if big e0 then e0 else e0 - 1)
            (a', d') = ratio e
            (q, r) = quotRem a' d'
            q' = case compare (2*r) d' of
                   LT -> q
                   GT -> q + 1
                   EQ -> if even q then q else q + 1
        in  scaleFloat32 e (fromInteger q')

instance Eq Float where
  (==) = primFloatEQ
  (/=) = primFloatNE

instance Ord Float where
  (<)  = primFloatLT
  (<=) = primFloatLE
  (>)  = primFloatGT
  (>=) = primFloatGE

instance Show Float where
  showsPrec = showSignedNeg (\ x -> x < 0 || isNegZeroFloat32 x) showFloat

{- in Text.Read.Internal
instance Read Float where
  readsPrec _ = readSigned $ \ r -> [ (primFloatRead s, t) | (s@(c:_), t) <- lex r, isDigit c ]
-}

instance Enum Float where
  succ x = x + 1
  pred x = x - 1
  toEnum n = fromIntegral n
  fromEnum = primFloatToInt
  -- NOTE: this intentionally differs from the Haskell Report.
  -- Use fractionalEnumFrom etc. to get the Report behavior.
  enumFrom = numericEnumFrom
  enumFromThen = numericEnumFromThen
  enumFromTo = numericEnumFromTo
  enumFromThenTo = numericEnumFromThenTo

instance Real Float where
  toRational x | isNaN x = rationalNaN
               | isInfinite x = if x < 0 then -rationalInfinity else rationalInfinity
               | isNegativeZero x = rationalNegativeZero
               | otherwise =
    case decodeFloat x of
      (m, e) -> toRational m * 2^^e

instance RealFrac Float where
  properFraction =
    let tr = fromInteger . _floatToInteger
    in  \ x ->
          let n = tr x
          in  primSeq n (n, x `primFloatSub` (primFloatTrunc x `primFloatAdd` 0.0))
  truncate = fromInteger . _floatToInteger
  floor    = (fromInteger . _floatToInteger) . primFloatFloor
  ceiling  = (fromInteger . _floatToInteger) . primFloatCeil
  round    = (fromInteger . _floatToInteger) . primFloatRint

instance Floating Float where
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

foreign import ccall unsafe "logf"  clog  :: Float -> Float
foreign import ccall unsafe "expf"  cexp  :: Float -> Float
foreign import ccall unsafe "sqrtf" csqrt :: Float -> Float
foreign import ccall unsafe "sinf"  csin  :: Float -> Float
foreign import ccall unsafe "cosf"  ccos  :: Float -> Float
foreign import ccall unsafe "tanf"  ctan  :: Float -> Float
foreign import ccall unsafe "asinf" casin :: Float -> Float
foreign import ccall unsafe "acosf" cacos :: Float -> Float
foreign import ccall unsafe "atanf" catan :: Float -> Float
foreign import ccall unsafe "atan2f" catan2 :: Float -> Float -> Float
foreign import ccall unsafe "scalbnf" cscalbn :: Float -> Int -> Float
foreign import ccall unsafe "powf"  cpow  :: Float -> Float -> Float

-- Assumes 32/64 bit floats
instance RealFloat Float where
  floatRadix     _ = 2
  floatDigits    _ = 24
  floatRange     _ = (-125,128)
  decodeFloat      = decodeFloat32
  encodeFloat      = encodeFloat32
  isNaN            = isNaNFloat32
  isInfinite       = isInfFloat32
  isDenormalized   = isDenFloat32
  isNegativeZero   = isNegZeroFloat32
  isIEEE         _ = True
  atan2 x y        = catan2 x y
  scaleFloat       = scaleFloat32

decodeFloat32 :: Float -> (Integer, Int)
decodeFloat32 x =
  let xw   = primWordFromFloatRaw x
      sign =  xw .&. 0x80000000
      expn = (xw .&. 0x7fffffff) `shiftR` 23
      mant =  xw .&. 0x007fffff
      neg  = if sign /= 0 then negate else id
      -- Haskell promises that the mantissa is normalized
      adjDenorm m e | abs m < (1 `shiftL` 23) = adjDenorm (2 * m) (e - 1)
                    | otherwise = (m, e)
  in  if expn == 0 then
        -- denormalized or 0
        if mant == 0 then
          (0, 0)  -- 0
        else
          adjDenorm (neg (_wordToInteger mant)) (-149)  -- denormalized
      else if expn == 0xff then
        -- infinity or NaN
        error "decodeFloat32: inf or NaN"
      else
        -- ordinary number, add hidden bit
        -- mant is offset-127, and assumes scaled mantissa (thus -23)
        (neg (_wordToInteger (mant .|. 0x00800000)),
         primWordToInt expn - 127 - 23)

isNaNFloat32 :: Float -> Bool
isNaNFloat32 x =
  let xw   = primWordFromFloatRaw x
      expn = (xw .&. 0x7fffffff) `shiftR` 23
      mant =  xw .&. 0x007fffff
  in  expn == 0xff && mant /= 0

isInfFloat32 :: Float -> Bool
isInfFloat32 x =
  let xw   = primWordFromFloatRaw x
      expn = (xw .&. 0x7fffffff) `shiftR` 23
      mant =  xw .&. 0x007fffff
  in  expn == 0xff && mant == 0

isDenFloat32 :: Float -> Bool
isDenFloat32 x =
  let xw   = primWordFromFloatRaw x
      expn = (xw .&. 0x7fffffff) `shiftR` 23
      mant =  xw .&. 0x007fffff
  in  expn == 0 && mant /= 0

isNegZeroFloat32 :: Float -> Bool
isNegZeroFloat32 x =
  primWordFromFloatRaw x == 0x80000000

scaleFloat32 :: Int -> Float -> Float
scaleFloat32 n x = cscalbn x n

encodeFloat32 :: Integer -> Int -> Float
encodeFloat32 mant expn = scaleFloat32 expn (fromInteger mant)

floatToDouble :: Float -> Double
floatToDouble = primFloatToDouble

doubleToFloat :: Double -> Float
doubleToFloat = primDoubleToFloat

castWord32ToFloat :: Word32 -> Float
castWord32ToFloat w = primWordToFloatRaw (primUnsafeCoerce w) -- Safety: Word32 is a newtype over Word

castFloatToWord32 :: Float -> Word32
castFloatToWord32 f = primUnsafeCoerce (primWordFromFloatRaw f) -- Safety: Word32 is a newtype over Word
