module Text where
import Data.Int(Int64)
import Data.Text as T
import Data.Text.Encoding
import qualified Data.Text.Lazy as TL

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
    , TL.foldr (\c _ -> c) '!' inf == 'x'
    , TL.lines ls == [TL.pack "a", TL.pack "bc", TL.pack "d"]
    , TL.unlines [TL.pack "a", TL.pack "b"] == TL.pack "a\nb\n"
    , TL.all (< 'g') mc && not (TL.all (< 'd') mc)
    , TL.any (== 'd') mc && not (TL.any (== 'z') mc) && TL.any (== 'x') inf
    , TL.concatMap (\c -> TL.pack [c, c]) mc == TL.pack "aabbccddeeff"
    , TL.elem 'e' mc && not (TL.elem 'z' mc) && TL.elem 'y' inf
    , TL.zip (TL.pack "abc") (TL.pack "12") == [('a','1'),('b','2')]
    , TL.span (< 'd') mc == (TL.pack "abc", TL.pack "def")
    , TL.break (== 'd') mc == (TL.pack "abc", TL.pack "def")
    , Prelude.all (not . T.null) (TL.toChunks (fst (TL.span (< 'a') mc)))
    , Prelude.all (not . T.null) (TL.toChunks (TL.filter (== 'e') mc))
    , TL.null (TL.filter (const False) mc)
    , TL.zipWith max (TL.pack "azc") (TL.pack "byd") == TL.pack "bzd"
    , TL.foldl1 (\a b -> if a > b then a else b) mc == 'f'
    , TL.foldr1 (\a b -> if a < b then a else b) mc == 'a'
    , TL.foldr1 const inf == 'x'
    , TL.scanl1 max (TL.pack "bacd") == TL.pack "bbcd"
    , TL.scanr1 max (TL.pack "bacd") == TL.pack "dddd"
    , (TL.count (TL.pack "ab") (TL.pack "ababab") :: Int64) == 3
    , TL.compareLength mc 6 == EQ && TL.compareLength mc 5 == GT && TL.compareLength mc 7 == LT
    ]
