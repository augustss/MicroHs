module MHSPrelude(
  module Control.Applicative,
  module Control.DeepSeq.Class,
  module Control.Error,
  module Control.Monad,
  module Control.Monad.Fail,
  module Control.Exception,
  module Data.Bool,
  module Data.Bounded,
  module Data.Char,
  module Data.Coerce,
  module Data.Double,
  module Data.Either,
  module Data.Enum,
  module Data.Eq,
  module Data.Float,
  module Data.Fractional,
  module Data.Function,
  module Data.Functor,
  module Data.Int.Int,
  module Data.Integer,
  module Data.Integral,
  module Data.List,
  module Data.Maybe,
  module Data.Monoid,
  module Data.Num,
  module Data.Ord,
  module Data.Ratio,
  module Data.Real,
  module Data.Records,
  module Data.Semigroup,
  module Data.String,
  module Data.Tuple,
  module Data.Typeable,
  module Data.Version,
  module System.IO.Base,
  module Text.Read,
  module Text.Show,
  default Foldable,
  first, second,
  _usingMhs, _wordSize,
  _isWindows,
  appendDot,
  wantGMP, wantImath, hasASM,
  compiledWithMhs,
  mhsFetchURL,
  Int64,
  Word,
  HasCallStack,
  MhsError(..), SLoc(..),
  ) where
import qualified Prelude()
--import Primitives(primRnfNoErr, primRnfErr)
import Control.Applicative(Applicative(..))
import Control.DeepSeq.Class
import Control.Error(error, undefined, errorWithoutStackTrace)
import Control.Exception
import Control.Monad(Monad(..), mapM, mapM_, sequence, sequence_, (=<<))
import Control.Monad.Fail(MonadFail(..))
import Data.Bool(Bool(..), (&&), (||), not, otherwise)
import Data.Bounded(Bounded(..))
import Data.Char(Char, String)
import Data.Coerce(coerce)
import Data.Double(Double)
import Data.Either(Either(..), either)
import Data.Enum(Enum(..))
import Data.Eq(Eq(..))
import Data.Float(Float)
import Data.Foldable(Foldable)
import Data.Fractional(Fractional(..), (^^), realToFrac)
import Data.Function(id, const, (.), flip, ($), seq, ($!), until, asTypeOf)
import Data.Functor(Functor(..), (<$>))
import Data.Int.Int(Int)
import Data.Int.Int64(Int64)
import Data.Integer(Integer)
import Data.Integral(Integral(..), fromIntegral, gcd, lcm, even, odd, (^))
import Data.List([](..), map, (++), filter, head, last, tail, init, null, length, (!!),
                 reverse, foldl, foldl1, foldr, foldr1, and, or, any, all,
                 sum, product, concat, concatMap, maximum, minimum,
                 scanl, scanl1, scanr, scanr1, iterate, repeat, replicate, cycle,
                 take, drop, splitAt, takeWhile, dropWhile, span, break,
                 elem, notElem, lookup, zip, zip3, zipWith, zipWith3, unzip, unzip3,
                 lines, words, unlines, unwords)
import Data.Maybe(Maybe(..), maybe)
import Data.Monoid(Monoid(..))
import Data.Num(Num(..), subtract)
import Data.Ord(Ord(..), Ordering(..))
import Data.Ratio(Rational)
import Data.Real(Real(..))
import Data.Records  -- needed for data types with fields
import Data.Semigroup
import Data.String(IsString(..), lines, unlines, words, unwords)
import Data.Tuple(fst, snd, curry, uncurry)
import Data.Version
import Data.Word(Word)
import System.IO.Base(IO, putChar, putStr, putStrLn, print, getLine, getContents, interact,
                      FilePath, readFile, writeFile, appendFile)
import Text.Read(readMaybe)
import Text.Show(Show(..), ShowS, shows, showChar, showString, showParen)
import {-# SOURCE #-} Data.Typeable
import Primitives(_wordSize, _isWindows)
import Data.Text(Text)
import Control.Exception(Exception, throw)
import Foreign.C.String(CString, withCString)

-- So we can detect mhs vs ghc
_usingMhs :: Bool
_usingMhs = True

default Foldable ([])

-------

appendDot :: Text -> Text -> Text
appendDot x y =
  _primitive "bs++." x y
  --x `append` pack "." `append` y

-- Exported by the runtime system to indicate if GMP/imath/assembly is enabled.
foreign import capi unsafe "want_gmp" want_gmp :: Int
foreign import capi unsafe "want_imath" want_imath :: Int
foreign import capi unsafe "has_asm" has_asm :: Int

wantGMP :: Bool
wantGMP = want_gmp /= 0

wantImath :: Bool
wantImath = want_imath /= 0

hasASM :: Bool
hasASM = has_asm /= 0

compiledWithMhs :: Bool
compiledWithMhs = True

-- Fetch a URL to a local file via the runtime (used on emscripten_web).
-- Returns 0 on success, -1 if unsupported (caller should use curl),
-- >0 for an HTTP error status, or -2 for a network/other error.
foreign import ccall unsafe "mhs_fetch_url" c_fetch_url :: CString -> CString -> IO Int

mhsFetchURL :: String -> FilePath -> IO Int
mhsFetchURL url dst =
  withCString url $ \ curl ->
    withCString dst $ \ cdst ->
      c_fetch_url curl cdst

instance NFData (a -> b) where
  rnf f = seq f ()

first :: forall a b c . (a -> c) -> (a, b) -> (c, b)
first f (a, b) = (f a, b)

second :: forall a b c . (b -> c) -> (a, b) -> (a, c)
second f (a, b) = (a, f b)

class HasCallStack
instance HasCallStack

---
-- This belongs in MicroHs.Error, but Hugs cannot derive Tyoeable
-- and GHC doesn't allow explicit Typeable instances.
data MhsError
  = MhsSyntaxError SLoc String String
  | MhsTypeError   SLoc String String String  -- header, expected, actual
  | MhsUndefError  SLoc String String         -- name space, ident
  | MhsAmbigError  SLoc String String String  -- name space, ident, alts
  | MhsOtherError  SLoc String
  | MhsError            String                -- no location
data SLoc = SLoc FilePath Int Int
  deriving (Show, Eq)
