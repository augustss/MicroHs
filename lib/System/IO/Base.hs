-- Copyright 2023,2024 Lennart Augustsson
-- See LICENSE file for full license.
module System.IO.Base(
  IO, Handle, FilePath,
  IOMode(..),
  stdin, stdout, stderr,
  hGetChar, hPutChar,
  hLookAhead,
  putChar, getChar,
  hClose, hFlush,
  openFile, openFileM,
  openBinaryFile, openBinaryFileM,
  hPutStr, hPutStrLn,
  putStr, putStrLn,
  print, hPrint,
  hGetContents, getContents,
  hGetLine, getLine,
  interact,
  writeFile, readFile, appendFile,
  writeBinaryFile, readBinaryFile,

  hPutBuf, hGetBuf,

  openTmpFile, openTempFile, openBinaryTempFile,

  withFile, withBinaryFile,

  BufferMode(..),
  hSetBuffering,
  hGetBuffering,

  IOException(..),

  hIsTerminalDevice,
  hFileSize,
  hSetFileSize,
  ) where
import qualified Prelude()              -- do not import Prelude
import Primitives
import Control.Applicative
import Control.Error
import Control.Exception.Internal(Exception(..), SomeAsyncException, SomeException, bracket, catch, evaluate, throwIO)
import Control.Monad
import Control.Monad.Fail
import Data.Bool
import Data.Bounded
import Data.Char
import Data.Either
import Data.Eq
import Data.Function
import Data.Functor
import Data.Int.Int
import Data.Int.Int64
import Data.Integer_Type
import Data.Integral
import Data.List
import Data.Maybe
import Data.Num
import Data.Ord
import Data.String
import Data.Tuple
import {-# SOURCE #-} Data.Typeable
import Text.Show
import Foreign.C.String
import Foreign.Marshal.Alloc
import Foreign.Ptr
import System.IO.Error
import System.IO_Handle(BufferMode(..))
import System.IO.Internal
import System.IO.Open
import System.IO.Unsafe

-- BFILE stuff
foreign import ccall unsafe "closeb"       c_closeb       ::                 Ptr BFILE -> IO ()
foreign import ccall unsafe "flushb"       c_flushb       ::                 Ptr BFILE -> IO ()
foreign import ccall unsafe "getb"         c_getb         ::                 Ptr BFILE -> IO Int
foreign import ccall unsafe "ungetb"       c_ungetb       :: Int ->          Ptr BFILE -> IO ()
foreign import ccall unsafe "putb"         c_putb         :: Int ->          Ptr BFILE -> IO ()
foreign import ccall unsafe "writeb"       c_writeb       :: Ptr a -> Int -> Ptr BFILE -> IO Int
foreign import ccall unsafe "readb"        c_readb        :: Ptr a -> Int -> Ptr BFILE -> IO Int
foreign import ccall unsafe "isattyb"      c_isattyb      ::                 Ptr BFILE -> IO Int
foreign import ccall unsafe "filesizeb"    c_filesizeb    ::                 Ptr BFILE -> IO Int64
foreign import ccall unsafe "setfilesizeb" c_setfilesizeb :: Int64 ->        Ptr BFILE -> IO Int

----------------------------------------------------------

hClose :: Handle -> IO ()
hClose h =
  -- Don't close the std handles, the runtime assume they remain open.
  if h == stdin then
    return ()
  else if h == stdout || h == stderr then
    hFlush h       -- closing would have flushed
  else
    hCloseReal h

hCloseReal :: Handle -> IO ()
hCloseReal h =
  modifyHandleMVar h $ \ (m, b) -> do
    case m of
      HClosed -> return ()
      HSemiClosed -> return ()
      _ -> do
        killHandle h
        withHandleAny h c_closeb
    return ((HClosed, b), ())

hFlush :: Handle -> IO ()
hFlush h = withHandleWr h c_flushb

hGetCharB :: Handle -> Ptr BFILE -> IO Char
hGetCharB h p = do
  c <- c_getb p
  if c == (-1::Int) then
    ioErrH h EOF "hGetChar"
  else if c `primIntAnd` 0x1ff800 == 0xd800 then
    ioErrH h InvalidArgument "hGetChar: surrogate"
  else
    return (chr c)

hGetChar :: Handle -> IO Char
hGetChar h = withHandleRd h $ hGetCharB h

hLookAhead :: Handle -> IO Char
hLookAhead h = withHandleRd h $ \ p -> do
  c <- hGetCharB h p
  c_ungetb (ord c) p
  return c

hPutChar :: Handle -> Char -> IO ()
hPutChar h c = chkOrd h (withHandleWr h . c_putb) c

openFile :: String -> IOMode -> IO Handle
openFile p m = do
  mh <- openFileM p m
  case mh of
    Nothing -> ioErr NoSuchThing "openFile" p
    Just h -> return h

putChar :: Char -> IO ()
putChar = hPutChar stdout

getChar :: IO Char
getChar = hGetChar stdin

print :: forall a . (Show a) => a -> IO ()
print a = putStrLn (show a)

hPrint :: forall a . (Show a) => Handle -> a -> IO ()
hPrint h a = hPutStrLn h (show a)

putStr :: String -> IO ()
putStr = hPutStr stdout

-- Take the handle's lock once per chunk instead of once per character.
-- The chunk is evaluated before the lock is taken, so that evaluating the
-- string may itself do I/O on the handle without holding the lock.
-- A chunk ends after a newline, so a line is written as soon as it has
-- been evaluated; a program like 'interact' still answers line by line.
-- If evaluating the chunk throws a synchronous exception, write the chunk
-- one character at a time, as before, so that the characters before the
-- failing one are still written.
hPutStr :: Handle -> String -> IO ()
hPutStr h = hPutStr' h False

hPutStrLn :: Handle -> String -> IO ()
hPutStrLn h = hPutStr' h True

hPutStr' :: Handle -> Bool -> String -> IO ()
hPutStr' h nl cs = do
  (_, b) <- getHandleMVar h
  case b of
    NoBuffering -> mapM_ (hPutChar h) cs >> when nl (hPutChar h '\n')
    _ -> hPutStrLB h nl cs

hPutStrLB :: Handle -> Bool -> String -> IO ()
hPutStrLB h nl [] = when nl (hPutChar h '\n')
hPutStrLB h nl cs = do
  m <- catch (fmap Right (evaluate $ splitLine cs 512 nl)) (return . Left)
  case m of
    Left e ->
      case fromException (e :: SomeException) of
        Just (_ :: SomeAsyncException) -> throwIO e
        Nothing -> hPutStrChunk h cs 512 >> throwIO e
    Right (ds, es, nl') -> do
      withHandleWr h $ \ p -> mapM_ (chkOrd h (\ i -> c_putb i p)) ds
      hPutStrLB h nl' es

-- Write at most n characters one by one (synchronous exception fallback).
-- The string comes before the count so primRnfNoErr cannot unfold the count.
hPutStrChunk :: Handle -> String -> Int -> IO ()
hPutStrChunk _ [] _ = return ()
hPutStrChunk h (c:cs) n = do
  hPutChar h c
  when (n > 1) $ hPutStrChunk h cs (n - 1)

chkOrd :: Handle -> (Int -> IO ()) -> Char -> IO ()
chkOrd h put c
  | i `primIntAnd` 0x1ff800 == 0xd800 = ioErrH h InvalidArgument "hPutChar: surrogate"
  | otherwise = put i
  where i = ord c

-- Split off at most n characters, ending after the first newline.
-- If nl is True and the string ends within the chunk, append '\n' to the
-- chunk and return False so hPutStrLn writes the line and its newline
-- under a single lock.
-- All characters in the first component will have been evaluated.
-- NOTE: The string comes first so that a partial application to just
-- the count does not reduce; primRnfNoErr would unfold that forever.
splitLine :: String -> Int -> Bool -> (String, String, Bool)
splitLine [] _ nl = if nl then ("\n", [], False) else ([], [], False)
splitLine (c:cs) n nl
  | c == '\n' || n <= 1 = ([c], cs, nl)
  | otherwise = case splitLine cs (n - 1) nl of (ds, es, nl') -> (c:ds, es, nl')

putStrLn :: String -> IO ()
putStrLn = hPutStrLn stdout

hGetLine :: Handle -> IO String
hGetLine h = loop ""
  where loop s = do
          c <- hGetChar h
          if c == '\n' then
            return (reverse s)
           else
            loop (c:s)

getLine :: IO String
getLine = hGetLine stdin

hPutCharRaw :: Handle -> Char -> IO ()
hPutCharRaw h c = chkOrd h (withHandleAny h . c_putb) c

hPutStrRaw :: Handle -> String -> IO ()
hPutStrRaw h = mapM_ (hPutCharRaw h)

writeFile :: FilePath -> String -> IO ()
writeFile p s = do
  h <- openFile p WriteMode
  hPutStrRaw h s
  hClose h

writeBinaryFile :: FilePath -> String -> IO ()
writeBinaryFile p s = do
  h <- openBinaryFile p WriteMode
  hPutStrRaw h s
  hClose h

appendFile :: FilePath -> String -> IO ()
appendFile p s = do
  h <- openFile p AppendMode
  hPutStrRaw h s
  hClose h

{-
-- Faster, but uses a lot more C memory.
writeFileFast :: FilePath -> String -> IO ()
writeFileFast p s = do
  h <- openFile p WriteMode
  (cs, l) <- newCAStringLen s
  n <- c_fwrite cs 1 l h
  free cs
  hClose h
  when (l /= n) $
    error "writeFileFast failed"
-}

-- Lazy readFile
readFile :: FilePath -> IO String
readFile p = do
  h <- openFile p ReadMode
  hGetContents h  --  can't close with lazy hGetContents

-- Lazy readFile
readBinaryFile :: FilePath -> IO String
readBinaryFile p = do
  h <- openBinaryFile p ReadMode
  hGetContents h  --  can't close with lazy hGetContents

-- Lazy hGetContents
hGetContents :: Handle -> IO String
hGetContents h = do
  modifyHandleMVar h $ \ (m, b) -> do
    unless (m == HRead || m == HReadWrite) (error "Bad Handle mode")
    return ((HSemiClosed, b), ())
  hGetContentsRaw h

hGetContentsRaw :: Handle -> IO String
hGetContentsRaw h =
  withHandleAny h $ \ p -> do
    c <- c_getb p
    if c == (-1::Int) then do
      -- EOF, so close the handle (unless stdin).
      -- The handle state is already HSemiClosed.
      unless (h == stdin) $ do
        killHandle h
        c_closeb p
      return ""
    else if c `primIntAnd` 0x1ff800 == 0xd800 then
      ioErrH h InvalidArgument "hGetContents: surrogate"
    else do
      cs <- unsafeInterleaveIO (hGetContentsRaw h)
      return (chr c : cs)

getContents :: IO String
getContents = hGetContents stdin

interact :: (String -> String) -> IO ()
interact f = getContents >>= putStr . f

openBinaryFile :: String -> IOMode -> IO Handle
openBinaryFile fn m = do
  mf <- openBinaryFileM fn m
  case mf of
    Nothing -> ioErr NoSuchThing "openBinaryFile" fn
    Just p -> return p

--------

ioErrH :: Handle -> IOErrorType -> String -> IO a
ioErrH h typ desc   = ioError $ IOError (Just h) typ "" desc Nothing Nothing

ioErr :: IOErrorType -> String -> String -> IO a
ioErr typ loc name = ioError $ IOError Nothing  typ loc "" Nothing (Just name)

--------

withFile :: forall r . FilePath -> IOMode -> (Handle -> IO r) -> IO r
withFile fn md io = bracket (openFile fn md) hClose io

withBinaryFile :: forall r . FilePath -> IOMode -> (Handle -> IO r) -> IO r
withBinaryFile fn md io = bracket (openBinaryFile fn md) hClose io

--------

splitTmp :: String -> (String, String)
splitTmp tmpl =
  case span (/= '.') (reverse tmpl) of
    (rsuf, "") -> (tmpl, "")
    (rsuf, _:rpre) -> (reverse rpre, '.':reverse rsuf)

-- Create a temporary file, take a prefix and a suffix
-- and returns a malloc()ed string.
foreign import ccall unsafe "tmpname" c_tmpname :: CString -> CString -> IO CString

chkNull :: String -> CString -> CString
chkNull s p | p == nullPtr = error s
            | otherwise = p

-- Create and open a temporary file.
openTmpFile :: String -> IO (String, Handle)
openTmpFile tmpl = do
  let (pre, suf) = splitTmp tmpl
  ctmp <- withCAString pre $ \ p -> withCAString suf $ fmap (chkNull "openTmpFile") . c_tmpname p
  tmp <- peekCAString ctmp
  free ctmp
  h <- openFile tmp ReadWriteMode
  return (tmp, h)

-- Sloppy implementation of openTempFile
openTempFile' :: (FilePath -> IOMode -> IO Handle) -> FilePath -> String -> IO (String, Handle)
openTempFile' open tmp tmplt = do
  let (pre, suf) = splitTmp tmplt
      loop n = do
        let fn = tmp ++ "/" ++ pre ++ show n ++ suf
        mh <- openFileM fn ReadMode
        case mh of
          Just h -> do
            hClose h
            loop (n+1 :: Int)
          Nothing -> do
            h <- open fn ReadWriteMode
            return (fn, h)
  loop 0

openTempFile :: FilePath -> String -> IO (String, Handle)
openTempFile = openTempFile' openFile

openBinaryTempFile :: FilePath -> String -> IO (String, Handle)
openBinaryTempFile = openTempFile' openBinaryFile

deriving instance Ord BufferMode
deriving instance Show BufferMode

-- XXX Only controls chunking in hPutStr/hPutStrLn; does not reconfigure the underlying BFILE buffering yet.
hSetBuffering :: Handle -> BufferMode -> IO ()
hSetBuffering h b = modifyHandleMVar h $ \ (s, _) -> return ((s, b), ())

-- XXX Returns the recorded mode (underlying BFILE buffering is not reconfigured yet).
hGetBuffering :: Handle -> IO BufferMode
hGetBuffering h = snd <$> getHandleMVar h

hPutBuf :: Handle -> Ptr a -> Int -> IO ()
hPutBuf h p n = do withHandleWr h $ c_writeb p n; return ()

hGetBuf :: Handle -> Ptr a -> Int -> IO Int
hGetBuf h p n = withHandleRd h $ c_readb p n

hIsTerminalDevice :: Handle -> IO Bool
hIsTerminalDevice h = do
  i <- withHandleAny h c_isattyb
  if i < 0 then
    ioErrH h InvalidArgument "hIsTerminalDevice"
   else
    return (i /= 0)

hFileSize :: Handle -> IO Integer
hFileSize h =
  withHandleLocked h $ \ st p ->
    case st of
      HClosed     -> ioError (mkIOError illegalOperationErrorType "hFileSize" (Just h) Nothing)
      HSemiClosed -> ioError (mkIOError illegalOperationErrorType "hFileSize" (Just h) Nothing)
      _ -> do
        i <- c_filesizeb p
        if i < 0 then
          ioErrH h InvalidArgument "hFileSize"
         else
          return (toInteger i)

hSetFileSize :: Handle -> Integer -> IO ()
hSetFileSize h sz =
  withHandleLocked h $ \ st p ->
    case st of
      HWrite     -> go p
      HReadWrite -> go p
      _          -> ioError (mkIOError illegalOperationErrorType "hSetFileSize" (Just h) Nothing)
  where
    go p = do
      when (sz < 0 || sz > toInteger (maxBound :: Int64)) $
        ioError (IOError (Just h) InvalidArgument "hSetFileSize" "size out of range" Nothing Nothing)
      r <- c_setfilesizeb (fromInteger sz) p
      when (r < 0) $
        ioError (IOError (Just h) IllegalOperation "hSetFileSize" "cannot set file size" Nothing Nothing)
