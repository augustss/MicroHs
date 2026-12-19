-- Copyright 2023,2024 Lennart Augustsson
-- See LICENSE file for full license.
module System.IO(
  module System.IO.Base,
  readIO,
  readLn,
  fixIO, FixIOException,
  Newline(..),
  NewlineMode(..),

  TextEncoding,
  mkTextEncoding, hSetEncoding, hGetEncoding,
  latin1, utf8, utf8_bom, utf16, utf16le, utf16be, utf32, utf32le, utf32be, localeEncoding, char8,
  SeekMode(..),
  hSeek,
  hTell,
  hIsOpen,
  hIsClosed,
  hIsReadable,
  hIsWritable,
  hIsSeekable,
  hIsTerminalDevice,
  hGetEcho,
  hSetEcho,
  hReady,
  hGetFd,
  hIsTextMode,

  ) where
import qualified Prelude()              -- do not import Prelude
import MiniPrelude
import Control.Concurrent.MVar
import Control.Exception
import Control.Monad.Fix
import Data.Bounded
import Data.Int.Int64
import Data.Integer_Type
import Foreign.C.Types(CInt)
import Foreign.Ptr
import Mhs.Builtin
import System.IO.Base
import System.IO.Error
import System.IO.Internal(BFILE, HandleState(..), getHandleState, withHandleLocked)
import System.IO.Unsafe(unsafeInterleaveIO)
import Text.Read

readLn :: Read a => IO a
readLn = getLine >>= readIO

readIO :: Read a => String -> IO a
readIO s =
  case (do { (x,t) <- reads s;
             ("","") <- lex t;
             return x }) of
    [x]    -> return x
    []     -> ioError (userError "Prelude.readIO: no parse")
    _      -> ioError (userError "Prelude.readIO: ambiguous parse")

------------------------------------------------

data FixIOException = FixIOException

instance Exception FixIOException

instance Show FixIOException where
  showsPrec _ FixIOException = showString "cyclic evaluation in fixIO"

fixIO :: (a -> IO a) -> IO a
fixIO k = do
    m <- newEmptyMVar
    ans <- unsafeInterleaveIO
             (readMVar m `catch` \ BlockedIndefinitelyOnMVar ->
                                   throwIO FixIOException)
    result <- k ans
    putMVar m result
    return result

instance MonadFix IO where
  mfix = fixIO

instance Semigroup a => Semigroup (IO a) where
  (<>) = liftA2 (<>)

instance Monoid a => Monoid (IO a) where
  mempty = pure mempty

data Newline = LF | CRLF
  deriving (Eq, Ord, Show, Read)

data NewlineMode = NewlineMode {inputNL :: Newline, outputNL :: Newline}
  deriving (Eq, Ord, Show, Read)

--------
-- For compatibility
-- This is a complete lie

data TextEncoding = UTF8

instance Show TextEncoding where
  show UTF8 = "UTF-8"

mkTextEncoding :: String -> IO TextEncoding
mkTextEncoding "UTF-8//ROUNDTRIP" = return UTF8
mkTextEncoding _ = error "unknown text encoding"

-- XXX Always in UTF8 mode
hSetEncoding :: Handle -> TextEncoding -> IO ()
hSetEncoding _ _ = return ()

hGetEncoding :: Handle -> IO (Maybe TextEncoding)
hGetEncoding _ = return (Just UTF8)

latin1, utf8, utf8_bom, utf16, utf16le, utf16be, utf32, utf32le, utf32be, localeEncoding, char8 :: TextEncoding
latin1 = UTF8
utf8 = UTF8
utf8_bom = UTF8
utf16 = UTF8
utf16le = UTF8
utf16be = UTF8
utf32 = UTF8
utf32le = UTF8
utf32be = UTF8
localeEncoding = UTF8
char8 = UTF8

-------

data SeekMode = AbsoluteSeek | RelativeSeek | SeekFromEnd
  deriving (Eq, Ord, Bounded, Enum, Read, Show)

-------

hIsOpen :: Handle -> IO Bool
hIsOpen h = do
  s <- getHandleState h
  return $
    case s of
      HSemiClosed -> False
      HClosed -> False
      _ -> True

hIsClosed :: Handle -> IO Bool
hIsClosed h = do
  s <- getHandleState h
  return $
    case s of
      HClosed -> True
      _ -> False

hIsReadable :: Handle -> IO Bool
hIsReadable h = do
  s <- getHandleState h
  return $
    case s of
      HRead -> True
      HReadWrite -> True
      _ -> False

hIsWritable :: Handle -> IO Bool
hIsWritable h = do
  s <- getHandleState h
  return $
    case s of
      HWrite -> True
      HReadWrite -> True
      _ -> False

foreign import ccall unsafe "seekb" c_seekb :: Int64 -> Int -> Ptr BFILE -> IO Int64

withOpenBFILE :: String -> Handle -> (Ptr BFILE -> IO a) -> IO a
withOpenBFILE loc h io =
  withHandleLocked h $ \ st p ->
    case st of
      HClosed     -> ioError (mkIOError illegalOperationErrorType loc (Just h) Nothing)
      HSemiClosed -> ioError (mkIOError illegalOperationErrorType loc (Just h) Nothing)
      _           -> io p

hIsSeekable :: Handle -> IO Bool
hIsSeekable h = withOpenBFILE "hIsSeekable" h (fmap (>= 0) . c_seekb 0 1)

hSeek :: Handle -> SeekMode -> Integer -> IO ()
hSeek h mode off = withOpenBFILE "hSeek" h $ \ p -> do
  when (off < toInteger (minBound :: Int64) || off > toInteger (maxBound :: Int64)) $
    ioError (IOError (Just h) InvalidArgument "hSeek" "offset out of range" Nothing Nothing)
  r <- c_seekb (fromInteger off) (fromEnum mode) p
  when (r < 0) $
    ioError (IOError (Just h) IllegalOperation "hSeek" "cannot seek" Nothing Nothing)

hTell :: Handle -> IO Integer
hTell h = withOpenBFILE "hTell" h $ \ p -> do
  r <- c_seekb 0 1 p
  if r < 0 then
    ioError (IOError (Just h) IllegalOperation "hTell" "handle is not seekable" Nothing Nothing)
   else
    return (toInteger r)

-- XXX This currently does nothing.
hGetEcho :: Handle -> IO Bool
hGetEcho _ = return True

-- XXX This currently does nothing.
hSetEcho :: Handle -> Bool -> IO ()
hSetEcho _ _ = return ()

-- XXX This currently does nothing.
hReady :: Handle -> IO Bool
hReady _ = return False

foreign import ccall unsafe "bfile_fd" c_bfile_fd :: Ptr BFILE -> IO CInt
foreign import ccall unsafe "bfile_is_text" c_bfile_is_text :: Ptr BFILE -> IO Int

-- | The OS file descriptor underlying a handle.
-- Fails with 'IllegalOperation' if the handle has no descriptor
-- (e.g. a memory handle). The descriptor is only valid while the
-- handle is open; flush the handle first if buffered output matters.
hGetFd :: Handle -> IO CInt
hGetFd h = withOpenBFILE "hGetFd" h $ \ p -> do
  fd <- c_bfile_fd p
  when (fd < 0) $
    ioError (IOError (Just h) IllegalOperation "hGetFd" "handle has no file descriptor" Nothing Nothing)
  return fd

-- | Whether the handle is in text mode, i.e. carries MicroHs'
-- UTF-8 transducer layer, as handles from 'openFile' do.
-- Handles from 'openBinaryFile' are not in text mode.
hIsTextMode :: Handle -> IO Bool
hIsTextMode h = withOpenBFILE "hIsTextMode" h $ fmap (/= 0) . c_bfile_is_text
