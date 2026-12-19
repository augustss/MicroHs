module HandleFd(main) where

import Control.Exception(finally)
import qualified Data.ByteString as BS
import Data.Char(chr, ord)
import System.Directory(removePathForcibly)
import System.IO
import System.IO.Error(tryIOError, isIllegalOperation)
import System.IO.StringHandle(withByteStringHandle)
import System.IO.Transducers(addBuffer, addUTF8)

expectIllegal :: String -> IO a -> IO ()
expectIllegal label act = do
  r <- tryIOError act
  case r of
    Left e  -> putStrLn $ label ++ ": illegal=" ++ show (isIllegalOperation e)
    Right _ -> putStrLn $ label ++ ": UNEXPECTED SUCCESS"

bsFromStr :: String -> BS.ByteString
bsFromStr = BS.pack . map (fromIntegral . ord)

main :: IO ()
main = do
  let fn = "handlefd.tmp"
      fn2 = "handlefd2.tmp"
  removePathForcibly fn
  removePathForcibly fn2
  finally (runTests fn fn2) (removePathForcibly fn >> removePathForcibly fn2)

runTests :: FilePath -> FilePath -> IO ()
runTests fn fn2 = do
  -- Text file handle: UTF-8 transducer over a FILE.
  ht <- openFile fn WriteMode
  print =<< hIsTextMode ht
  fdT <- hGetFd ht
  print (fdT >= 0)
  print . (fdT ==) =<< hGetFd ht

  -- Binary file handle: raw FILE layer, a different descriptor.
  hb <- openBinaryFile fn2 WriteMode
  print =<< hIsTextMode hb
  fdB <- hGetFd hb
  print (fdB >= 0)
  print (fdB /= fdT)
  hClose hb

  -- Standard handles are text handles with distinct descriptors.
  print =<< hIsTextMode stdout
  print =<< hIsTextMode stderr
  print =<< hIsTextMode stdin
  fdOut <- hGetFd stdout
  fdErr <- hGetFd stderr
  print (fdOut >= 0 && fdErr >= 0 && fdOut /= fdErr)

  -- UTF-8 transducer added over a binary handle is a text handle
  -- on the same underlying descriptor.
  hu0 <- openBinaryFile fn2 ReadWriteMode
  fdU0 <- hGetFd hu0
  hu <- addUTF8 hu0
  print =<< hIsTextMode hu
  print . (== fdU0) =<< hGetFd hu
  hClose hu

  -- Buffering transducer over a binary handle stays binary.
  hw0 <- openBinaryFile fn2 ReadWriteMode
  hw <- addBuffer (BlockBuffering Nothing) hw0
  print =<< hIsTextMode hw
  print . (>= 0) =<< hGetFd hw
  hClose hw

  hClose ht

  -- Memory handles have no file descriptor and are not text handles.
  withByteStringHandle (bsFromStr "abc") $ \ hm -> do
    print =<< hIsTextMode hm
    expectIllegal "mem fd" (hGetFd hm)

  -- Closed handles are rejected by both queries.
  hc <- openFile fn ReadMode
  hClose hc
  expectIllegal "closed text" (hIsTextMode hc)
  expectIllegal "closed fd" (hGetFd hc)
