module Foreign.C.String(
  CString, CStringLen,
  newCAString, newCAStringLen,
  peekCAString, peekCAStringLen,
  withCAString, withCAStringLen,
  newCString, newCStringLen,
  peekCString, peekCStringLen,
  withCString, withCStringLen,
  castCharToCChar, castCCharToChar,
  castCharToCUChar, castCUCharToChar,
  castCharToCSChar, castCSCharToChar,
  charIsRepresentable,
  CWString, CWStringLen,
  newCWString, newCWStringLen,
  peekCWString, peekCWStringLen,
  withCWString, withCWStringLen,
  ) where
import qualified Prelude()              -- do not import Prelude
import Primitives
import Control.Exception.Internal(bracket)
import Control.Monad
import Data.Bool
import Data.ByteString.Internal as BS
import Data.Char(Char, String, chr, ord)
import Data.Coerce(coerce)
import Data.Eq
import Data.Function
import Data.Int.Int8(Int8)
import Data.Integral(fromIntegral)
import Data.Num
import Data.Ord
import Data.Tuple(fst)
import Data.Word.Word8
import Foreign.C.Types(CChar(..), CSChar(..), CUChar(..), CWchar(..))
import Foreign.Ptr(Ptr, castPtr)
--import Foreign.ForeignPtr(withForeignPtr)
import Foreign.Marshal.Alloc
import Foreign.Marshal.Utils(copyBytes)
import Foreign.Storable

type CString = Ptr CChar
type CStringLen = (Ptr CChar, Int)

-- The coercion is OK, because we will only use the lower 8 bits
-- of each Char.  That's what the A signifies.
-- String and [Word8] have the same representation.
stringToWord8s :: String -> [Word8]
stringToWord8s = primUnsafeCoerce
word8sToString :: [Word8] -> String
word8sToString = primUnsafeCoerce

newCAString :: String -> IO CString
newCAString s = packIO (stringToWord8s s) >>= getCString

newCAStringLen :: String -> IO CStringLen
newCAStringLen s = packIO (stringToWord8s s) >>= getCStringLen

getCStringLen :: ByteString -> IO (CString, Int)
getCStringLen bs = do
  p <- getCString bs
  let l = primBSlength bs
  l `seq` return (p, l)   -- evaluate l so we don't hold on to the bs

withCAString :: forall a . String -> (CString -> IO a) -> IO a
withCAString s = bracket (newCAString s) free

withCAStringLen :: forall a . String -> (CStringLen -> IO a) -> IO a
withCAStringLen s = bracket (newCAStringLen s) (free . fst)

peekCAString :: CString -> IO String
peekCAString cstr = do
  bs <- primPackCString cstr
  return (word8sToString (unpack bs))

peekCAStringLen :: CStringLen -> IO String
peekCAStringLen (cstr, len) = do
  bs <- primPackCStringLen cstr len
  return (word8sToString (unpack bs))

------------------------------------------------------

newCString :: String -> IO CString
newCString s = packUTF8IO s >>= getCString

newCStringLen :: String -> IO CStringLen
newCStringLen s = packUTF8IO s >>= getCStringLen

withCString :: forall a . String -> (CString -> IO a) -> IO a
withCString s = bracket (newCString s) free

withCStringLen :: forall a . String -> (CStringLen -> IO a) -> IO a
withCStringLen s = bracket (newCStringLen s) (free . fst)

peekCString :: CString -> IO String
peekCString cstr = do
  bs <- primPackCString cstr
  return (primBSfromUTF8 bs)

peekCStringLen :: CStringLen -> IO String
peekCStringLen (cstr, len) = do
  bs <- primPackCStringLen cstr len
  return (primBSfromUTF8 bs)

------------------------------------------------------

cCharIsSigned :: Bool
cCharIsSigned = primPerformIO $
  alloca $ \ p -> do
    poke p (CChar 255)
    c <- peek p
    return (c < (0 :: CChar))

castCharToCChar :: Char -> CChar
castCharToCChar c =
  if cCharIsSigned then
    CChar (fromIntegral (fromIntegral (ord c) :: Int8))
  else
    CChar (ord c `primIntAnd` 0xff)

castCCharToChar :: CChar -> Char
castCCharToChar (CChar i) = chr (i `primIntAnd` 0xff)

castCharToCUChar :: Char -> CUChar
castCharToCUChar c = CUChar (primIntToWord (ord c `primIntAnd` 0xff))

castCUCharToChar :: CUChar -> Char
castCUCharToChar (CUChar w) = chr (primWordToInt w `primIntAnd` 0xff)

castCharToCSChar :: Char -> CSChar
castCharToCSChar c = CSChar (fromIntegral (fromIntegral (ord c) :: Int8))

castCSCharToChar :: CSChar -> Char
castCSCharToChar (CSChar i) = chr (i `primIntAnd` 0xff)

charIsRepresentable :: Char -> IO Bool
charIsRepresentable c = return ((ord c `primIntAnd` 0x1ff800) /= 0xd800)

------------------------------------------------------

type CWString = Ptr CWchar
type CWStringLen = (Ptr CWchar, Int)

newCWString :: String -> IO CWString
newCWString s = do
  let n = goLen s 0
  p <- mallocBytes ((n + 1) * sizeOf (CWchar 0))
  goPoke p 0 s
  pokeElemOff p n (CWchar 0)
  return p
  where
    goLen [] acc = acc
    goLen (_:xs) acc = goLen xs (acc + 1)
    goPoke _ _ [] = return ()
    goPoke p i (c:cs) = pokeElemOff p i (CWchar (ord c)) >> goPoke p (i + 1) cs

newCWStringLen :: String -> IO CWStringLen
newCWStringLen s = do
  let n = goLen s 0
  p <- mallocBytes (n * sizeOf (CWchar 0))
  goPoke p 0 s
  return (p, n)
  where
    goLen [] acc = acc
    goLen (_:xs) acc = goLen xs (acc + 1)
    goPoke _ _ [] = return ()
    goPoke p i (c:cs) = pokeElemOff p i (CWchar (ord c)) >> goPoke p (i + 1) cs

withCWString :: forall a . String -> (CWString -> IO a) -> IO a
withCWString s = bracket (newCWString s) free

withCWStringLen :: forall a . String -> (CWStringLen -> IO a) -> IO a
withCWStringLen s = bracket (newCWStringLen s) (free . fst)

peekCWString :: CWString -> IO String
peekCWString p = go 0
  where
    go i = do
      CWchar w <- peekElemOff p i
      if w == 0 then
        return []
      else do
        cs <- go (i + 1)
        return (chr w : cs)

peekCWStringLen :: CWStringLen -> IO String
peekCWStringLen (p, len) = go (len - 1) []
  where
    go i acc
      | i < 0     = return acc
      | otherwise = do
          CWchar w <- peekElemOff p i
          go (i - 1) (chr w : acc)


------------------------------------------------------

-- Copy the data from a bytestring and add a 0 at the end.
getCString :: ByteString -> IO (Ptr CChar)
--getCString = _primitive "bsgetptr"
getCString bs = 
  withForeignPtr (primBS2FPtr bs) $ \ p -> do   -- raw pointer to the bytestring
    let l = BS.length bs
    buf <- mallocBytes (l + 1)
    copyBytes buf p l                           -- copy the bytestring
    pokeByteOff buf l (0 :: Word8)              -- and add a trailing 0
    return (castPtr buf)

-- Avoid circular dependency
withForeignPtr :: ForeignPtr a -> (Ptr a -> IO b) -> IO b
withForeignPtr fp io =
  io (primForeignPtrToPtr fp) `primBind` \ b ->
  primTouch fp `primThen` primReturn b
