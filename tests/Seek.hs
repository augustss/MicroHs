module Seek(main) where

import Control.Exception
import Control.Monad
import qualified Data.ByteString as BS
import Data.Char(chr, ord)
import System.Directory(removePathForcibly)
import System.IO
import System.IO.Error
import System.IO.StringHandle
import System.IO.Transducers

expectIllegal :: String -> IO a -> IO ()
expectIllegal label act = do
  r <- tryIOError act
  case r of
    Left e  -> putStrLn $ label ++ ": illegal=" ++ show (isIllegalOperation e)
    Right _ -> putStrLn $ label ++ ": UNEXPECTED SUCCESS"

expectIOErr :: String -> IO a -> IO ()
expectIOErr label act = do
  r <- tryIOError act
  case r of
    Left _  -> putStrLn $ label ++ ": err=True"
    Right _ -> putStrLn $ label ++ ": UNEXPECTED SUCCESS"

readN :: Handle -> Int -> IO String
readN h n = replicateM n (hGetChar h)

bsFromStr :: String -> BS.ByteString
bsFromStr = BS.pack . map (fromIntegral . ord)

strFromBS :: BS.ByteString -> String
strFromBS = map (chr . fromIntegral) . BS.unpack

checkNonSeekable :: String -> Handle -> IO ()
checkNonSeekable label h = do
  s <- hIsSeekable h
  putStrLn $ label ++ " seekable=" ++ show s
  expectIllegal (label ++ " tell") (hTell h)
  expectIllegal (label ++ " seek") (hSeek h AbsoluteSeek 0)

testTransducerRW :: FilePath -> String -> (Handle -> IO Handle) -> IO ()
testTransducerRW fn label addT = do
  h0 <- openBinaryFile fn WriteMode
  h <- addT h0
  checkNonSeekable (label ++ "-wr") h
  hPutStr h "hello world 12345"
  hClose h

  h1 <- openBinaryFile fn ReadMode
  hr <- addT h1
  checkNonSeekable (label ++ "-rd") hr
  s <- readN hr 17
  putStrLn $ label ++ " roundtrip=" ++ show (s == "hello world 12345")
  hClose hr

main :: IO ()
main = do
  let fn = "seektest.tmp"
  removePathForcibly fn
  finally (runTests fn) (removePathForcibly fn)

runTests :: FilePath -> IO ()
runTests fn = do
  putStrLn "=== binary file ==="
  h <- openBinaryFile fn ReadWriteMode
  print =<< hIsSeekable h
  print =<< hTell h
  hPutStr h "0123456789"
  print =<< hTell h
  hSeek h AbsoluteSeek 3
  print =<< hTell h
  print =<< hGetChar h
  print =<< hTell h
  print =<< hLookAhead h
  print =<< hTell h
  print =<< hGetChar h
  print =<< hTell h
  hSeek h RelativeSeek (-2)
  print =<< hTell h
  print =<< hGetChar h
  hSeek h RelativeSeek 3
  print =<< hTell h
  print =<< hGetChar h
  hSeek h SeekFromEnd (-2)
  print =<< hTell h
  print =<< hGetChar h
  hSeek h SeekFromEnd 0
  print =<< hTell h

  -- Overwrite in middle
  hSeek h AbsoluteSeek 2
  hPutStr h "XY"
  hFlush h
  print =<< hTell h
  hSeek h AbsoluteSeek 0
  print =<< readN h 10

  -- Seek past EOF and write (zero-filled gap)
  hSeek h SeekFromEnd 3
  print =<< hTell h
  hPutChar h 'Z'
  hFlush h
  print =<< hTell h
  hSeek h AbsoluteSeek 10
  print =<< readN h 4

  -- Error cases
  expectIllegal "bin neg abs" (hSeek h AbsoluteSeek (-1))
  expectIllegal "bin neg rel" (hSeek h RelativeSeek (-100))
  expectIllegal "bin neg end" (hSeek h SeekFromEnd (-100))
  expectIOErr "bin huge pos" (hSeek h AbsoluteSeek (10 ^ (30 :: Int)))
  expectIOErr "bin huge neg" (hSeek h RelativeSeek (-(10 ^ (30 :: Int))))

  -- Closed handle errors
  hClose h
  expectIllegal "closed seekable" (hIsSeekable h)
  expectIllegal "closed tell" (hTell h)
  expectIllegal "closed seek" (hSeek h AbsoluteSeek 0)

  -- Semi-closed handle errors
  hs <- openBinaryFile fn ReadMode
  cs <- hGetContents hs
  expectIllegal "semiclosed seekable" (hIsSeekable hs)
  expectIllegal "semiclosed tell" (hTell hs)
  expectIllegal "semiclosed seek" (hSeek hs AbsoluteSeek 0)
  print (length cs)

  putStrLn "=== text file & std ==="
  checkNonSeekable "stdin" stdin
  checkNonSeekable "stdout" stdout
  checkNonSeekable "stderr" stderr
  ht <- openFile fn ReadMode
  checkNonSeekable "openFile" ht
  hClose ht

  putStrLn "=== mem rd ==="
  withByteStringHandle (bsFromStr "abcdefghij") $ \ hm -> do
    print =<< hIsSeekable hm
    print =<< hTell hm
    print =<< hFileSize hm
    hSeek hm AbsoluteSeek 4
    print =<< hGetChar hm
    print =<< hTell hm
    print =<< hLookAhead hm
    print =<< hTell hm
    print =<< hGetChar hm
    print =<< hTell hm
    hSeek hm RelativeSeek (-3)
    print =<< hGetChar hm
    hSeek hm SeekFromEnd (-1)
    print =<< hGetChar hm
    hSeek hm SeekFromEnd 5
    print =<< hTell hm
    r <- tryIOError (hGetChar hm)
    print (either isEOFError (const False) r)
    expectIllegal "mem rd neg" (hSeek hm AbsoluteSeek (-1))

  putStrLn "=== mem wr ==="
  bs1 <- handleWriteToByteString $ \ hm -> do
    print =<< hIsSeekable hm
    print =<< hTell hm
    hPutStr hm "abcdef"
    print =<< hTell hm
    hSeek hm AbsoluteSeek 2
    hPutStr hm "XY"
    print =<< hTell hm
    hSeek hm SeekFromEnd 3
    print =<< hTell hm
    hPutChar hm 'Z'
    print =<< hTell hm
    hSeek hm AbsoluteSeek 1
    print =<< hTell hm
  print (strFromBS bs1)

  bs2 <- handleWriteToByteString $ \ hm -> do
    hPutStr hm "hi"
    hSeek hm SeekFromEnd 5
    print =<< hTell hm
  print (strFromBS bs2)

  putStrLn "=== buf ==="
  hw0 <- openBinaryFile fn WriteMode
  hw <- addBuffer (BlockBuffering (Just 4)) hw0
  print =<< hIsSeekable hw
  hPutStr hw "abcdefghij"
  print =<< hTell hw
  hSeek hw AbsoluteSeek 3
  hPutStr hw "12"
  print =<< hTell hw
  hSeek hw SeekFromEnd 0
  print =<< hTell hw
  hClose hw

  hr0 <- openBinaryFile fn ReadMode
  hr <- addBuffer (BlockBuffering (Just 4)) hr0
  print =<< hIsSeekable hr
  print =<< hTell hr
  print =<< hGetChar hr
  print =<< hTell hr
  print =<< hLookAhead hr
  print =<< hTell hr
  print =<< hGetChar hr
  print =<< hTell hr
  hSeek hr RelativeSeek 2
  print =<< hTell hr
  print =<< hGetChar hr
  hSeek hr RelativeSeek (-3)
  print =<< hTell hr
  print =<< hGetChar hr
  hSeek hr SeekFromEnd (-2)
  print =<< hTell hr
  print =<< hGetChar hr
  expectIllegal "buf neg abs" (hSeek hr AbsoluteSeek (-5))
  print =<< hGetChar hr
  hClose hr

  -- ReadWrite with BFILE_buf (read -> RelativeSeek 0 -> write)
  hrw0 <- openBinaryFile fn ReadWriteMode
  hrw <- addBuffer (BlockBuffering (Just 4)) hrw0
  hPutStr hrw "012345"
  hSeek hrw AbsoluteSeek 0
  print =<< readN hrw 2
  hSeek hrw RelativeSeek 0
  hPutChar hrw 'X'
  hSeek hrw AbsoluteSeek 0
  print =<< readN hrw 6
  hClose hrw

  -- ReadWrite with BFILE_buf switching directly between read and write without hSeek
  writeFile fn "abcdef"
  hrw2a <- openBinaryFile fn ReadWriteMode
  hrw2 <- addBuffer (BlockBuffering (Just 4)) hrw2a
  c1 <- hGetChar hrw2
  hPutStr hrw2 "XY"
  c2 <- hGetChar hrw2
  hPutChar hrw2 'Z'
  hClose hrw2
  print (c1, c2)
  print =<< readFile fn

  -- Buffer wrapping non-seekable transducer must be non-seekable
  hbn0 <- openBinaryFile fn ReadMode
  hbn1 <- addUTF8 hbn0
  hbn <- addBuffer (BlockBuffering (Just 4)) hbn1
  checkNonSeekable "buf+utf8" hbn
  hClose hbn

  putStrLn "=== transducers ==="
  testTransducerRW fn "utf8" addUTF8
  testTransducerRW fn "crlf" addCRLF
  testTransducerRW fn "base64" addBase64
  testTransducerRW fn "rle" addRLE
  testTransducerRW fn "lz77" addLZ77
  testTransducerRW fn "bwt" addBWT
  testTransducerRW fn "lzma" addLZMA

  putStrLn "=== ReadWriteMode & hFileSize flush ==="
  -- Existing file must not be truncated by ReadWriteMode (text & binary)
  writeFile fn "abcdefghij"
  hrwt <- openFile fn ReadWriteMode
  print =<< hFileSize hrwt
  print =<< hGetChar hrwt
  hClose hrwt

  hrwb <- openBinaryFile fn ReadWriteMode
  print =<< hFileSize hrwb
  print =<< hIsSeekable hrwb
  print =<< hTell hrwb
  hSeek hrwb AbsoluteSeek 3
  print =<< hGetChar hrwb
  hSeek hrwb AbsoluteSeek 4
  hPutStr hrwb "XY"
  -- hFileSize after unflushed write at EOF must flush first
  hSeek hrwb SeekFromEnd 0
  hPutStr hrwb "!!"
  print =<< hFileSize hrwb
  hSeek hrwb AbsoluteSeek 0
  print =<< readN hrwb 12
  hClose hrwb

  -- ReadWriteMode creates missing file (text & binary) and hFileSize flushes
  removePathForcibly fn
  hc1 <- openFile fn ReadWriteMode
  print =<< hFileSize hc1
  hPutStr hc1 "hello"
  print =<< hFileSize hc1
  hClose hc1

  removePathForcibly fn
  hc2 <- openBinaryFile fn ReadWriteMode
  print =<< hFileSize hc2
  hPutStr hc2 "world!"
  print =<< hFileSize hc2
  hClose hc2

  -- hFileSize on ReadMode must not disturb hLookAhead / read position
  hlk <- openBinaryFile fn ReadMode
  print =<< hGetChar hlk
  print =<< hLookAhead hlk
  print =<< hFileSize hlk
  print =<< hGetChar hlk
  hClose hlk

  putStrLn "=== hSetFileSize ==="
  -- Binary ReadWriteMode: truncate, extend (zero-filled), truncate to 0
  hsf <- openBinaryFile fn ReadWriteMode
  hSetFileSize hsf 4
  print =<< hFileSize hsf
  hSeek hsf AbsoluteSeek 0
  print =<< readN hsf 4
  hSetFileSize hsf 7
  print =<< hFileSize hsf
  hSeek hsf AbsoluteSeek 0
  print =<< readN hsf 7
  hSetFileSize hsf 0
  print =<< hFileSize hsf

  -- Unflushed writes are flushed before truncation
  hSeek hsf AbsoluteSeek 0
  hPutStr hsf "abcdef"
  hSetFileSize hsf 3
  print =<< hFileSize hsf
  hSeek hsf AbsoluteSeek 0
  print =<< readN hsf 3

  -- Stale read buffer is invalidated when truncating below current position
  hSeek hsf AbsoluteSeek 0
  print =<< readN hsf 2
  hSetFileSize hsf 1
  reof <- tryIOError (hGetChar hsf)
  print (either isEOFError (const False) reof)
  hClose hsf

  -- Text handle WriteMode: unflushed write + hSetFileSize
  hst <- openFile fn WriteMode
  hPutStr hst "hello world"
  hSetFileSize hst 5
  print =<< hFileSize hst
  hClose hst
  print =<< readBinaryFile fn

  -- AppendMode: hSetFileSize + append
  hsa <- openBinaryFile fn AppendMode
  hSetFileSize hsa 2
  hPutStr hsa "!"
  print =<< hFileSize hsa
  hClose hsa
  print =<< readBinaryFile fn

  -- BFILE_buf: unflushed writes flushed by hFileSize and hSetFileSize
  hsb0 <- openBinaryFile fn WriteMode
  hsb <- addBuffer (BlockBuffering (Just 4)) hsb0
  hPutStr hsb "abcdefghij"
  print =<< hFileSize hsb
  hSetFileSize hsb 5
  print =<< hFileSize hsb
  hClose hsb
  print =<< readBinaryFile fn

  -- BFILE_mem (writable): truncate & extend
  bs3 <- handleWriteToByteString $ \ hm -> do
    hPutStr hm "abcdef"
    hSetFileSize hm 3
    print =<< hFileSize hm
    hSetFileSize hm 5
    print =<< hFileSize hm
  print (strFromBS bs3)

  -- hSetFileSize & hFileSize error cases
  hrerr <- openBinaryFile fn ReadMode
  expectIllegal "setsize readmode" (hSetFileSize hrerr 0)
  hClose hrerr
  expectIllegal "filesize closed" (hFileSize hrerr)
  expectIllegal "setsize closed" (hSetFileSize hrerr 0)

  hssc <- openBinaryFile fn ReadMode
  cssc <- hGetContents hssc
  expectIllegal "filesize semiclosed" (hFileSize hssc)
  expectIllegal "setsize semiclosed" (hSetFileSize hssc 0)
  print (length cssc)

  withByteStringHandle (bsFromStr "abc") $ \ hm ->
    expectIllegal "setsize mem rd" (hSetFileSize hm 1)

  hwerr <- openBinaryFile fn ReadWriteMode
  expectIOErr "setsize neg" (hSetFileSize hwerr (-1))
  expectIOErr "setsize huge" (hSetFileSize hwerr (10 ^ (30 :: Int)))
  hClose hwerr

  hlz0 <- openBinaryFile fn WriteMode
  hlz <- addLZ77 hlz0
  expectIllegal "setsize lz77" (hSetFileSize hlz 0)
  hClose hlz

  putStrLn "=== hIsEOF ==="
  let _ = isEOF :: IO Bool
  -- Empty file
  writeFile fn ""
  he0 <- openFile fn ReadMode
  print =<< hIsEOF he0
  print =<< hIsEOF he0
  hClose he0

  -- Text file with ASCII + multi-byte UTF-8, repeated hIsEOF & hLookAhead
  writeFile fn "a\955"
  he1 <- openFile fn ReadMode
  print =<< hIsEOF he1
  print =<< hIsEOF he1
  print =<< hLookAhead he1
  print =<< hIsEOF he1
  print =<< hGetChar he1
  print =<< hIsEOF he1
  print =<< hIsEOF he1
  print =<< hGetChar he1
  print =<< hIsEOF he1
  print =<< hIsEOF he1
  hClose he1

  -- Binary file: hIsEOF must preserve hTell position
  writeBinaryFile fn "xy"
  he2 <- openBinaryFile fn ReadMode
  print =<< hIsEOF he2
  print =<< hTell he2
  print =<< hGetChar he2
  print =<< hIsEOF he2
  print =<< hTell he2
  print =<< hGetChar he2
  print =<< hIsEOF he2
  print =<< hTell he2
  hClose he2

  -- Buffered handle
  he30 <- openBinaryFile fn ReadMode
  he3 <- addBuffer (BlockBuffering (Just 4)) he30
  print =<< hIsEOF he3
  print =<< readN he3 2
  print =<< hIsEOF he3
  hClose he3

  -- Memory handle (empty and non-empty)
  withByteStringHandle (bsFromStr "") (print <=< hIsEOF)
  withByteStringHandle (bsFromStr "z") $ \ hm -> do
    print =<< hIsEOF hm
    print =<< hGetChar hm
    print =<< hIsEOF hm

  -- Error cases: closed, semi-closed, WriteMode, AppendMode, stdout, stderr
  expectIllegal "eof closed" (hIsEOF he0)
  hesc <- openFile fn ReadMode
  cs_eof <- hGetContents hesc
  expectIllegal "eof semiclosed" (hIsEOF hesc)
  print (length cs_eof)
  hew <- openFile fn WriteMode
  expectIllegal "eof writemode" (hIsEOF hew)
  hClose hew
  hea <- openFile fn AppendMode
  expectIllegal "eof appendmode" (hIsEOF hea)
  hClose hea
  expectIllegal "eof stdout" (hIsEOF stdout)
  expectIllegal "eof stderr" (hIsEOF stderr)
