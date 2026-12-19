module HandleFd(main) where

import Control.Exception(finally)
import qualified Data.ByteString as BS
import Data.Char(ord)
import System.Directory(removePathForcibly)
import System.IO
import System.IO.Error(tryIOError, isIllegalOperation)
import System.IO.StringHandle(withByteStringHandle)
import System.IO.Transducers(addBuffer, addCRLF, addUTF8)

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
  print =<< hGetEncoding ht
  fdT <- hGetFd ht
  print (fdT >= 0)
  print . (fdT ==) =<< hGetFd ht

  -- Binary file handle: raw FILE layer, a different descriptor.
  hb <- openBinaryFile fn2 WriteMode
  print =<< hGetEncoding hb
  fdB <- hGetFd hb
  print (fdB >= 0)
  print (fdB /= fdT)
  hClose hb

  -- Standard handles are text handles with distinct descriptors.
  print =<< hGetEncoding stdout
  print =<< hGetEncoding stderr
  print =<< hGetEncoding stdin
  fdOut <- hGetFd stdout
  fdErr <- hGetFd stderr
  print (fdOut >= 0 && fdErr >= 0 && fdOut /= fdErr)

  -- UTF-8 transducer added over a binary handle is a text handle
  -- on the same underlying descriptor.
  hu0 <- openBinaryFile fn2 ReadWriteMode
  fdU0 <- hGetFd hu0
  hu <- addUTF8 hu0
  print =<< hGetEncoding hu
  print . (== fdU0) =<< hGetFd hu
  hClose hu

  -- Buffering transducer over a binary handle stays binary.
  hw0 <- openBinaryFile fn2 ReadWriteMode
  hw <- addBuffer (BlockBuffering Nothing) hw0
  print =<< hGetEncoding hw
  print . (>= 0) =<< hGetFd hw
  hClose hw

  -- CRLF transducer over a text handle stays text and keeps its fd.
  hcrlf0 <- openFile fn2 ReadWriteMode
  fdC0 <- hGetFd hcrlf0
  hcrlf <- addCRLF hcrlf0
  print =<< hGetEncoding hcrlf
  print . (== fdC0) =<< hGetFd hcrlf
  hClose hcrlf

  -- CRLF transducer over a binary handle stays binary and keeps its fd.
  hbc0 <- openBinaryFile fn2 ReadWriteMode
  fdBC0 <- hGetFd hbc0
  hbc <- addCRLF hbc0
  print =<< hGetEncoding hbc
  print . (== fdBC0) =<< hGetFd hbc
  hClose hbc

  hClose ht

  -- Memory handles have no file descriptor and are not text handles.
  withByteStringHandle (bsFromStr "abc") $ \ hm -> do
    print =<< hGetEncoding hm
    expectIllegal "mem fd" (hGetFd hm)

  -- Closed handles are rejected by both queries.
  hc <- openFile fn ReadMode
  hClose hc
  expectIllegal "closed enc" (hGetEncoding hc)
  expectIllegal "closed fd" (hGetFd hc)
