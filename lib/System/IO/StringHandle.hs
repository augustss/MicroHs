module System.IO.StringHandle(handleWriteToString, stringToHandle, withByteStringHandle, handleWriteToByteString) where
import Prelude; import MiniPrelude
import qualified Data.ByteString.Internal as BS
import Foreign.C.String
import Foreign.C.Types
import Foreign.ForeignPtr
import Foreign.Marshal.Alloc
import Foreign.Marshal.Utils
import Foreign.Ptr
import Foreign.Storable
import System.IO
import System.IO.Internal

foreign import ccall unsafe "openb_wr_mem"          c_openb_wr_mem          :: IO (Ptr BFILE)
foreign import ccall unsafe "openb_rd_mem"          c_openb_rd_mem          :: CString -> Int -> IO (Ptr BFILE)
foreign import ccall unsafe "get_mem"               c_get_mem               :: Ptr BFILE -> Ptr CString -> Ptr Int -> IO ()

-- Turn all writes to a Handle into a String.
-- The action should flush, but not close not the handle.
handleWriteToString :: (Handle -> IO ()) -> IO String
handleWriteToString act = do
  bf <- c_openb_wr_mem                         -- create a buffer
  h <- mkHandle "handleToString" bf (HWrite, LineBuffering)
  act h
  with nullPtr $ \ bufp ->
    with 0 $ \ lenp -> do
      -- get buffer and length; h must be alive here, its finalizer closes bf
      withHandleAny h $ \ bf' -> c_get_mem bf' bufp lenp
      buf <- peek bufp
      len <- peek lenp
      res <- peekCAStringLen (buf, len)        -- encode as a string
      free buf                                 -- free owned memory
      -- Things go wrong if we close here and have stacked transducers.
      -- Let the GC close.
      return res

-- Make a Handle that will read from a String.
-- Caller should close the Handle.
stringToHandle :: String -> IO Handle
stringToHandle file = do
  (ptr, len) <- newCAStringLen file            -- make memory buffer
  bf <- c_openb_rd_mem ptr len                 -- open it for reading
  mkHandle "stringToHandle" bf (HRead, LineBuffering)  -- and make a handle

-- Turn all writes to a Handle into a ByteString.
-- The action should flush, but not close not the handle.
handleWriteToByteString :: (Handle -> IO ()) -> IO BS.ByteString
handleWriteToByteString act = do
  bf <- c_openb_wr_mem                         -- create a buffer
  h <- mkHandle "handleToByteString" bf (HWrite, LineBuffering)
  act h
  with nullPtr $ \ bufp ->
    with 0 $ \ lenp -> do
      -- get buffer and length; h must be alive here, its finalizer closes bf
      withHandleAny h $ \ bf' -> c_get_mem bf' bufp lenp
      buf <- peek bufp
      len <- peek lenp
      res <- BS.primPackCStringLen buf len        -- create the bytestring
      free buf                                 -- free owned memory
      -- Things go wrong if we close here and have stacked transducers.
      -- Let the GC close.
      return res

withByteStringHandle :: BS.ByteString -> (Handle -> IO a) -> IO a
withByteStringHandle bs act = do
  let fp = BS.primBS2FPtr bs
  withForeignPtr fp $ \ p -> do
    bf <- c_openb_rd_mem p (BS.primBSlength bs)
    h <- mkHandle "withByteStringHandle" bf (HRead, LineBuffering)
    act h
