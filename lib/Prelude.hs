-- Copyright 2023, 2024, 2025 Lennart Augustsson
-- See LICENSE file for full license.
module Prelude(
  module Control.Applicative,
  module Control.Error,
  module Control.Monad,
  module Control.Monad.Fail,
  module Data.Bool,
  module Data.Bounded,
  module Data.Char,
  module Data.Either,
  module Data.Enum,
  module Data.Eq,
  module Data.Floating,
  module Data.Foldable,
  module Data.Fractional,
  module Data.Function,
  module Data.Functor,
  module Data.Int.Int,
  module Data.Integer,
  module Data.Integral,
  module Data.List,
  module Data.Maybe,
  module Data.Monoid.Internal,
  module Data.Num,
  module Data.Ord,
  module Data.Ratio,
  module Data.Real,
  module Data.RealFloat,
  module Data.RealFrac,
  module Data.String,
  module Data.Traversable,
  module Data.Tuple,
  module Data.Word.Word,
  module System.IO,
  module System.IO.Error,
  module Text.Read,
  module Text.Show,
  Float, Double,
  default Num,
  default IsString,
  default Foldable,
  _usingMhs, _wordSize,
  _isLinux, _isMacOS, _isWindows,
  ) where
import qualified Prelude()              -- do not import Prelude
import Control.Applicative(Applicative(..))
import Control.Error(error, undefined, errorWithoutStackTrace)
import Control.Monad(Monad(..), (=<<))
import Control.Monad.Fail(MonadFail(..))
import Data.Bool(Bool(..), (&&), (||), not, otherwise)
import Data.Bounded(Bounded(..))
import Data.Char(Char, String)
import Data.Double(Double)
import Data.Float(Float)
import Data.Either(Either(..), either)
import Data.Enum(Enum(..))
import Data.Eq(Eq(..))
import Data.Floating(Floating(pi, exp, log, sqrt, (**), logBase,
                              sin, cos, tan, asin, acos, atan,
                              sinh, cosh, tanh, asinh, acosh, atanh))
import Data.Foldable(Foldable(foldMap, elem, foldl, foldl', foldl1, foldr, foldr1, length, maximum, minimum, null, product, sum),
                     all, and, any, concat, concatMap, mapM_, notElem, or, sequence_)
import Data.Fractional(Fractional(..), (^^), realToFrac)
import Data.Function(id, const, (.), flip, ($), seq, ($!), until, asTypeOf)
import Data.Functor(Functor(..), (<$>))
import Data.Int.Int(Int)
import Data.Integer(Integer)
import Data.Integral(Integral(quot, rem, div, mod, quotRem, divMod, toInteger),
                     fromIntegral, gcd, lcm, even, odd, (^))
import Data.List([](..), map, (++), filter, head, last, tail, init, (!!),
                 reverse,
                 scanl, scanl1, scanr, scanr1, iterate, repeat, replicate, cycle,
                 take, drop, splitAt, takeWhile, dropWhile, span, break,
                 lookup, zip, zip3, zipWith, zipWith3, unzip, unzip3,
                 lines, words, unlines, unwords)
import Data.Maybe(Maybe(..), maybe)
import Data.Monoid.Internal(Monoid(..), Semigroup((<>)))
import Data.Num(Num((+), (-), (*), negate, abs, signum, fromInteger), subtract)
import Data.Ord(Ord(..), Ordering(..))
import Data.Ratio(Rational)
import Data.Real(Real(..))
import Data.RealFloat(RealFloat(..))
import Data.RealFrac(RealFrac(..))
import Data.String(IsString(..), lines, unlines, words, unwords)
import Data.Traversable(Traversable(traverse, sequenceA, mapM, sequence))
import Data.Tuple(fst, snd, curry, uncurry)
import Data.Word.Word(Word)
import System.IO(IO, putChar, putStr, putStrLn, print, getChar, getLine, getContents, interact,
                 FilePath, readFile, writeFile, appendFile, readLn, readIO)
import System.IO.Error(IOError, ioError, userError)
import Text.Read(ReadS, Read(..), read, reads, readParen, lex)  -- include readPrec/readListPrec for packages guarding GHC.Read with __GLASGOW_HASKELL__
import Text.Show(Show(..), ShowS, shows, showChar, showString, showParen)
import Primitives(_usingMhs, _wordSize, _isLinux, _isMacOS, _isWindows)

import Data.Orphans()  -- Extra instances

default Num (Integer, Double)
default IsString (String)
default Foldable ([])
