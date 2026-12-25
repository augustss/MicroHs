-- Copyright 2026 Lennart Augustsson
-- See LICENSE file for full license.
module Data.Text.Foreign
  ( -- * Interoperability with native code
    I8
    -- * Safe conversion functions
  , fromPtr
  , fromPtr0
  , useAsPtr
  , asForeignPtr
    -- ** Encoding as UTF-8
  , peekCString
  , withCString
  , peekCStringLen
  , withCStringLen
    -- * Unsafe conversion code
  , lengthWord8
  , unsafeCopyToPtr
    -- * Low-level manipulation
  , dropWord8
  , takeWord8
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Unsafe as BSU
import Data.Text (Text, empty)
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Word (Word8)
import Foreign.C.String (CString, CStringLen)
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrBytes, withForeignPtr)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (pokeByteOff)

-- | A type representing a number of UTF-8 code units.
newtype I8 = I8 Int
  deriving (Read, Show)
  deriving newtype (Bounded, Enum, Eq, Integral, Num, Ord, Real)

-- | /O(n)/ Create a new 'Text' from a 'Ptr' 'Word8' by copying the
-- contents of the array.
fromPtr :: Ptr Word8 -> I8 -> IO Text
fromPtr _   (I8 len) | len <= 0 = return empty
fromPtr ptr (I8 len) = do
  bs <- BS.packCStringLen (castPtr ptr, len)
  return $! decodeUtf8 bs

-- | /O(n)/ Create a new 'Text' from a 'Ptr' 'Word8' by copying the
-- contents of the NUL-terminated array.
fromPtr0 :: Ptr Word8 -> IO Text
fromPtr0 ptr = do
  bs <- BS.packCString (castPtr ptr)
  return $! decodeUtf8 bs

-- | /O(n)/ Return the length of a 'Text' in UTF-8 'Word8' code units.
lengthWord8 :: Text -> Int
lengthWord8 = BS.length . encodeUtf8

-- | /O(n)/ Copy a 'Text' to an array. The array is assumed to be big
-- enough to hold the contents of the entire 'Text'.
unsafeCopyToPtr :: Text -> Ptr Word8 -> IO ()
unsafeCopyToPtr t dst =
  BSU.unsafeUseAsCStringLen (encodeUtf8 t) $ \ (src, len) ->
    copyBytes dst (castPtr src) len

-- | /O(n)/ Perform an action on a temporary, mutable copy of a 'Text'.
-- The copy is freed as soon as the action returns.
useAsPtr :: Text -> (Ptr Word8 -> I8 -> IO a) -> IO a
useAsPtr t action =
  BSU.unsafeUseAsCStringLen (encodeUtf8 t) $ \ (src, len) ->
    allocaBytes len $ \ buf -> do
      copyBytes buf (castPtr src) len
      action buf (I8 len)

-- | /O(n)/ Make a mutable copy of a 'Text'.
asForeignPtr :: Text -> IO (ForeignPtr Word8, I8)
asForeignPtr t =
  BSU.unsafeUseAsCStringLen (encodeUtf8 t) $ \ (src, len) -> do
    fp <- mallocForeignPtrBytes len
    withForeignPtr fp $ \ buf -> copyBytes buf (castPtr src) len
    return (fp, I8 len)

-- | Marshal a 'Text' into a C string with a trailing NUL byte,
-- encoded as UTF-8 in temporary storage.
withCString :: Text -> (CString -> IO a) -> IO a
withCString t action =
  BSU.unsafeUseAsCStringLen (encodeUtf8 t) $ \ (src, len) ->
    allocaBytes (len + 1) $ \ buf -> do
      copyBytes (castPtr buf) (castPtr src) len
      pokeByteOff buf len (0 :: Word8)
      action buf

-- | /O(n)/ Decode a null-terminated C string, which is assumed
-- to have been encoded as UTF-8.
peekCString :: CString -> IO Text
peekCString cs = do
  bs <- BS.packCString cs
  return $! decodeUtf8 bs

-- | /O(n)/ Decode a C string with explicit length, which is assumed
-- to have been encoded as UTF-8.
peekCStringLen :: CStringLen -> IO Text
peekCStringLen csl = do
  bs <- BS.packCStringLen csl
  return $! decodeUtf8 bs

-- | Marshal a 'Text' into a C string encoded as UTF-8 in temporary
-- storage, with explicit length information.
withCStringLen :: Text -> (CStringLen -> IO a) -> IO a
withCStringLen t = BSU.unsafeUseAsCStringLen (encodeUtf8 t)

-- | /O(n)/ Return the prefix of the 'Text' of @n@ 'Word8' units in length,
-- advancing the split point if @n@ falls inside a multi-byte code point.
takeWord8 :: I8 -> Text -> Text
takeWord8 n t = fst (splitAtWord8 n t)

-- | /O(n)/ Return the suffix of the 'Text' with @n@ 'Word8' units dropped,
-- advancing the split point if @n@ falls inside a multi-byte code point.
dropWord8 :: I8 -> Text -> Text
dropWord8 n t = snd (splitAtWord8 n t)

splitAtWord8 :: I8 -> Text -> (Text, Text)
splitAtWord8 (I8 n) t
  | n <= 0               = (empty, t)
  | n >= len || m >= len = (t, empty)
  | otherwise            = (decodeUtf8 (BSU.unsafeTake m bs), decodeUtf8 (BSU.unsafeDrop m bs))
  where
    bs = encodeUtf8 t
    len = BS.length bs
    m | w0 <  0x80 = n     -- last char is ASCII
      | w0 >= 0xF0 = n + 3 -- last char starts 4-byte sequence
      | w0 >= 0xE0 = n + 2 -- last char starts 3-byte sequence
      | w0 >= 0xC0 = n + 1 -- last char starts 2-byte sequence
      | w1 >= 0xF0 = n + 2 -- pre-last char starts 4-byte sequence
      | w1 >= 0xE0 = n + 1 -- pre-last char starts 3-byte sequence
      | w1 >= 0xC0 = n     -- pre-last char starts 2-byte sequence
      | w2 >= 0xF0 = n + 1 -- pre-pre-last char starts 4-byte sequence
      | otherwise  = n     -- pre-pre-last char starts 3-byte sequence
    w0 = BSU.unsafeIndex bs (n - 1)
    w1 = BSU.unsafeIndex bs (n - 2)
    w2 = BSU.unsafeIndex bs (n - 3)
