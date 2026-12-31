module Mhs.MutUArr(
  UArrElem(..),
  MutSTUArr(..),
  newMutSTUArr,
  newMutSTUArrB,
  unsafeReadMutSTUArr,
  unsafeWriteMutSTUArr,
  MutIOUArr(..),
  newMutIOUArr,
  newMutIOUArrB,
  unsafeReadMutIOUArr,
  unsafeWriteMutIOUArr,
  sameByteString,
  withMutIOUArr,
  ) where
import qualified Prelude(); import MiniPrelude
import Primitives(_wordSize)
import Control.Error(undefined)
import Control.Monad.ST
import Control.Monad.ST_Type
import Data.ByteString.Internal
import Data.Double(Double)
import Data.Float(Float)
import Data.Int
import Data.Word
import Foreign.ForeignPtr
import Foreign.Ptr
import Foreign.StablePtr
import Mhs.Builtin

-- Must match enum bs_elem_kind in src/runtime/eval.c
primBSReadKind :: Int -> ByteString -> Int -> IO a
primBSReadKind = _primitive "BS.read"

primBSWriteKind :: Int -> ByteString -> Int -> a -> IO ()
primBSWriteKind = _primitive "BS.write"

wordSizeInBytes :: Int
wordSizeInBytes = _wordSize `quot` 8

class UArrElem a where
  uarrElemSize :: a -> Int
  uarrRead  :: ByteString -> Int -> IO a
  uarrWrite :: ByteString -> Int -> a -> IO ()

instance UArrElem Word8         where { uarrElemSize _ = 1;               uarrRead = primBSReadKind 0;  uarrWrite = primBSWriteKind 0 }
instance UArrElem Word16        where { uarrElemSize _ = 2;               uarrRead = primBSReadKind 1;  uarrWrite = primBSWriteKind 1 }
instance UArrElem Word32        where { uarrElemSize _ = 4;               uarrRead = primBSReadKind 2;  uarrWrite = primBSWriteKind 2 }
instance UArrElem Int8          where { uarrElemSize _ = 1;               uarrRead = primBSReadKind 3;  uarrWrite = primBSWriteKind 3 }
instance UArrElem Int16         where { uarrElemSize _ = 2;               uarrRead = primBSReadKind 4;  uarrWrite = primBSWriteKind 4 }
instance UArrElem Int32         where { uarrElemSize _ = 4;               uarrRead = primBSReadKind 5;  uarrWrite = primBSWriteKind 5 }
instance UArrElem Char          where { uarrElemSize _ = 4;               uarrRead = primBSReadKind 5;  uarrWrite = primBSWriteKind 5 }
instance UArrElem Int           where { uarrElemSize _ = wordSizeInBytes; uarrRead = primBSReadKind 6;  uarrWrite = primBSWriteKind 6 }
instance UArrElem Word          where { uarrElemSize _ = wordSizeInBytes; uarrRead = primBSReadKind 6;  uarrWrite = primBSWriteKind 6 }
instance UArrElem (StablePtr a) where { uarrElemSize _ = wordSizeInBytes; uarrRead = primBSReadKind 6;  uarrWrite = primBSWriteKind 6 }
instance UArrElem Int64         where { uarrElemSize _ = 8;               uarrRead = primBSReadKind 7;  uarrWrite = primBSWriteKind 7 }
instance UArrElem Word64        where { uarrElemSize _ = 8;               uarrRead = primBSReadKind 7;  uarrWrite = primBSWriteKind 7 }
instance UArrElem Float         where { uarrElemSize _ = 4;               uarrRead = primBSReadKind 8;  uarrWrite = primBSWriteKind 8 }
instance UArrElem Double        where { uarrElemSize _ = 8;               uarrRead = primBSReadKind 9;  uarrWrite = primBSWriteKind 9 }
instance UArrElem (Ptr a)       where { uarrElemSize _ = wordSizeInBytes; uarrRead = primBSReadKind 10; uarrWrite = primBSWriteKind 10 }
instance UArrElem (FunPtr a)    where { uarrElemSize _ = wordSizeInBytes; uarrRead = primBSReadKind 11; uarrWrite = primBSWriteKind 11 }

newtype MutSTUArr s a = MutSTUArr (MutIOUArr a)
  deriving (Eq)

newMutSTUArrB :: forall s a . (UArrElem a) => Word8 -> Int -> ST s (MutSTUArr s a)
newMutSTUArrB b n = ST $ MutSTUArr <$> newMutIOUArrB b n

newMutSTUArr :: forall s a . (UArrElem a) => Int -> ST s (MutSTUArr s a)
newMutSTUArr n = ST $ MutSTUArr <$> newMutIOUArr n

unsafeReadMutSTUArr :: (UArrElem a) => MutSTUArr s a -> Int -> ST s a
unsafeReadMutSTUArr (MutSTUArr bs) i = ST $ unsafeReadMutIOUArr bs i

unsafeWriteMutSTUArr :: (UArrElem a) => MutSTUArr s a -> Int -> a -> ST s ()
unsafeWriteMutSTUArr (MutSTUArr bs) i a = ST $ unsafeWriteMutIOUArr bs i a

newtype MutIOUArr a = MutIOUArr ByteString

instance Eq (MutIOUArr a) where
  MutIOUArr a == MutIOUArr b  =  primBSsame a b

newMutIOUArrB :: forall a . (UArrElem a) => Word8 -> Int -> IO (MutIOUArr a)
newMutIOUArrB b n = return (MutIOUArr (primBSreplicate (n * uarrElemSize (undefined :: a)) b))

newMutIOUArr :: forall a . (UArrElem a) => Int -> IO (MutIOUArr a)
newMutIOUArr = newMutIOUArrB 0

unsafeReadMutIOUArr :: (UArrElem a) => MutIOUArr a -> Int -> IO a
unsafeReadMutIOUArr (MutIOUArr bs) i = uarrRead bs i

unsafeWriteMutIOUArr :: (UArrElem a) => MutIOUArr a -> Int -> a -> IO ()
unsafeWriteMutIOUArr (MutIOUArr bs) i a = uarrWrite bs i a

withMutIOUArr :: MutIOUArr a -> (Ptr a -> IO b) -> IO b
withMutIOUArr (MutIOUArr bs) act = withForeignPtr (primBS2FPtr bs) (act . castPtr)
