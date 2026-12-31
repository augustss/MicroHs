module Text where
import Data.Int(Int64)
import Data.IORef
import qualified Data.List.NonEmpty as NE
import Data.Maybe(isNothing)
import Data.Text as T
import Data.Text.Encoding
import qualified Data.Text.Foreign as TF
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.IO as TLIO
import Foreign.ForeignPtr(withForeignPtr)
import Foreign.Marshal.Alloc(allocaBytes)
import Foreign.Ptr(castPtr)
import System.Directory(removePathForcibly)
import System.IO(IOMode(..), withFile)

bs1 :: Text
bs1 = pack "abc"

bs2 :: Text
bs2 = pack "abd"

bs3 :: Text
bs3 = pack "ab"

bs4 :: Text
bs4 = pack "acd"

main :: IO ()
main = do
  print (unpack bs1)
  print bs1
  print $ bs1 `append` bs2
  print [ op x y | op <- [(==), (/=), (<), (<=), (>), (>=)]
                 , x <- [bs1, bs2, bs3, bs4]
                 , y <- [bs1, bs2, bs3, bs4]
        ]
  print [ compare x y | x <- [bs1, bs2, bs3, bs4], y <- [bs1, bs2, bs3, bs4] ]
  print ("abc" :: Text)
  print (T.head bs1)
  print (T.tail bs1)
  print (T.uncons bs1)
  print (T.null bs1)
  print (T.null (pack ""))
  print (pack "\xD800") -- low surrogate
  print (pack "\xDFFF") -- high surrogate

  -- Data.Text.Encoding
  print $ decodeLatin1 "äöüß"

  let text = "øßΞóïűæいהłДป็ş" :: Text
  print $ encodeUtf8 text
  print $ encodeUtf16LE text
  print $ encodeUtf16BE text
  print $ encodeUtf32LE text
  print $ encodeUtf32BE text
  print $ decodeUtf8 (encodeUtf8 text) == text
  print $ decodeUtf16LE (encodeUtf16LE text) == text
  print $ decodeUtf16BE (encodeUtf16BE text) == text
  print $ decodeUtf32LE (encodeUtf32LE text) == text
  print $ decodeUtf32BE (encodeUtf32BE text) == text

  -- Data.Text.Lazy
  let mc = TL.fromChunks [T.pack "ab", T.pack "cd", T.pack "ef"]
      ws = TL.fromChunks [T.pack "  foo ", T.pack "bar\tbaz ", T.pack " qux  "]
      ls = TL.fromChunks [T.pack "a\nb", T.pack "c\n", T.pack "d\n"]
      inf = TL.fromChunks (repeat (T.pack "xy"))
  print $ and
    [ TL.show (123 :: Int) == TL.pack "123"
    , TL.words ws == [TL.pack "foo", TL.pack "bar", TL.pack "baz", TL.pack "qux"]
    , TL.unwords [TL.pack "foo", TL.pack "bar"] == TL.pack "foo bar"
    , TL.foldr (:) "" mc == "abcdef"
    , TL.foldr const '!' inf == 'x'
    , TL.lines ls == [TL.pack "a", TL.pack "bc", TL.pack "d"]
    , TL.unlines [TL.pack "a", TL.pack "b"] == TL.pack "a\nb\n"
    , TL.all (< 'g') mc && not (TL.all (< 'd') mc)
    , TL.any (== 'd') mc && not (TL.any (== 'z') mc) && TL.any (== 'x') inf
    , TL.concatMap (\c -> TL.pack [c, c]) mc == TL.pack "aabbccddeeff"
    , TL.elem 'e' mc && not (TL.elem 'z' mc) && TL.elem 'y' inf
    , TL.zip (TL.pack "abc") (TL.pack "12") == [('a','1'),('b','2')]
    , TL.span (< 'd') mc == (TL.pack "abc", TL.pack "def")
    , TL.break (== 'd') mc == (TL.pack "abc", TL.pack "def")
    , not (Prelude.any T.null (TL.toChunks (fst (TL.span (< 'a') mc))))
    , not (Prelude.any T.null (TL.toChunks (TL.filter (== 'e') mc)))
    , TL.null (TL.filter (const False) mc)
    , TL.zipWith max (TL.pack "azc") (TL.pack "byd") == TL.pack "bzd"
    , TL.foldl1 max mc == 'f'
    , TL.foldr1 min mc == 'a'
    , TL.foldr1 const inf == 'x'
    , TL.scanl1 max (TL.pack "bacd") == TL.pack "bbcd"
    , TL.scanr1 max (TL.pack "bacd") == TL.pack "dddd"
    , (TL.count (TL.pack "ab") (TL.pack "ababab") :: Int64) == 3
    , TL.compareLength mc 6 == EQ && TL.compareLength mc 5 == GT && TL.compareLength mc 7 == LT
    , TL.isAscii mc && TL.isAscii (TL.pack "a\0b") && not (TL.isAscii (TL.pack "a\955"))
    , TL.foldl1' max mc == 'f'
    , TL.foldlM' (\ acc c -> Just (c : acc)) "" mc == Just "fedcba"
    , TL.take 7 (TL.repeat 'z') == TL.pack "zzzzzzz"
    , TL.take 7 (TL.cycle (TL.pack "ab")) == TL.pack "abababa"
    , TL.take 5 (TL.iterate succ 'a') == TL.pack "abcde"
    , NE.toList (TL.initsNE mc) == TL.inits mc
    , NE.toList (TL.tailsNE mc) == TL.tails mc
    , TL.commonPrefixes (TL.pack "foobar") (TL.pack "fooquux") == Just (TL.pack "foo", TL.pack "bar", TL.pack "quux")
    , isNothing (TL.commonPrefixes (TL.pack "abc") (TL.pack "xyz"))
    , TL.breakOnAll (TL.pack "/") (TL.pack "a/b/c/") == [(TL.pack "a", TL.pack "/b/c/"), (TL.pack "a/b", TL.pack "/c/"), (TL.pack "a/b/c", TL.pack "/")]
    , TL.breakOnAll (TL.pack "aa") (TL.pack "aaa") == [(TL.empty, TL.pack "aaa")]
    , TL.spanM (Just . (< 'd')) mc == Just (TL.pack "abc", TL.pack "def")
    , TL.spanEndM (Just . (> 'c')) mc == Just (TL.pack "abc", TL.pack "def")
    , fmap (TL.take 3 . fst) (TL.spanM (Just . (< 'd')) (TL.iterate succ 'a')) == Just (TL.pack "abc")
    ]
  -- Lazy spanM / spanEndM evaluation order across chunk boundaries
  refL1 <- newIORef ""
  rl1 <- TL.spanM (\ c -> modifyIORef' refL1 (c :) >> return (c < 'd')) mc
  vl1 <- readIORef refL1
  refL2 <- newIORef ""
  rl2 <- TL.spanEndM (\ c -> modifyIORef' refL2 (c :) >> return (c > 'c')) mc
  vl2 <- readIORef refL2
  print (rl1 == (TL.pack "abc", TL.pack "def"), Prelude.reverse vl1 == "abcd", rl2 == (TL.pack "abc", TL.pack "def"), Prelude.reverse vl2 == "fedc")

  -- Data.Text.Lazy.IO
  let _ = (TLIO.interact, TLIO.getContents, TLIO.getLine, TLIO.putStr, TLIO.putStrLn)
      fn = "textlazyio.tmp"
  TLIO.writeFile fn (TL.fromChunks [T.pack "hello ", T.pack "\955\n"])
  TLIO.appendFile fn (TL.pack "world\n")
  cAll <- TLIO.readFile fn
  okAll <- return $! cAll == TL.pack "hello \955\nworld\n"
  (l1, l2) <- withFile fn ReadMode $ \ h -> do
    a <- TLIO.hGetLine h
    b <- TLIO.hGetLine h
    return (a, b)
  withFile fn WriteMode $ \ h -> TLIO.hPutStrLn h (TL.fromChunks [T.pack "line", T.pack "1"])
  okLn <- withFile fn ReadMode $ \ h -> do
    c <- TLIO.hGetContents h
    return $! c == TL.pack "line1\n"
  removePathForcibly fn
  print (okAll, l1 == TL.pack "hello \955", l2 == TL.pack "world", okLn)

  -- Data.Text.Foreign
  let tf1 = T.pack "a\8364\128512z"   -- 1 + 3 + 4 + 1 = 9 UTF-8 bytes
      tfNul = T.pack "a\0\955"        -- 1 + 1 + 2 = 4 UTF-8 bytes (modified UTF-8 internally)
  rPtr <- TF.useAsPtr tf1 $ \ p n -> do
    t' <- TF.fromPtr p n
    return (fromIntegral n == (9 :: Int), t' == tf1)
  rPtrNul <- TF.useAsPtr tfNul $ \ p n -> do
    t' <- TF.fromPtr p n
    return (fromIntegral n == (4 :: Int), t' == tfNul)
  (fpF, fpN) <- TF.asForeignPtr tf1
  tFromFP <- withForeignPtr fpF $ \ p -> TF.fromPtr p fpN
  tCopy <- allocaBytes (TF.lengthWord8 tfNul) $ \ p -> do
    TF.unsafeCopyToPtr tfNul p
    TF.fromPtr p (fromIntegral (TF.lengthWord8 tfNul))
  tCS <- TF.withCString tf1 TF.peekCString
  tCS0 <- TF.withCString tf1 (TF.fromPtr0 . castPtr)
  tCSL <- TF.withCStringLen tfNul $ \ csl@(_, l) -> do
    t' <- TF.peekCStringLen csl
    return (l == 4, t' == tfNul)
  let tw = [ TF.takeWord8 n tf1 | n <- [0..10] ]
      dw = [ TF.dropWord8 n tf1 | n <- [0..10] ]
  print $ and
    [ TF.lengthWord8 tf1 == 9
    , TF.lengthWord8 tfNul == 4
    , rPtr == (True, True)
    , rPtrNul == (True, True)
    , tFromFP == tf1
    , tCopy == tfNul
    , tCS == tf1
    , tCS0 == tf1
    , tCSL == (True, True)
    , tw == [ T.empty, T.pack "a"
            , T.pack "a\8364", T.pack "a\8364", T.pack "a\8364"
            , T.pack "a\8364\128512", T.pack "a\8364\128512", T.pack "a\8364\128512", T.pack "a\8364\128512"
            , tf1, tf1 ]
    , dw == [ tf1, T.pack "\8364\128512z"
            , T.pack "\128512z", T.pack "\128512z", T.pack "\128512z"
            , T.pack "z", T.pack "z", T.pack "z", T.pack "z"
            , T.empty, T.empty ]
    , TF.takeWord8 2 tfNul == T.pack "a\0"
    , TF.dropWord8 2 tfNul == T.pack "\955"
    ]
