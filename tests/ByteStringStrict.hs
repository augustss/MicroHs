module ByteStringStrict(main) where
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC

-- toStrict . fromStrict round-trips a strict ByteString.
main :: IO ()
main = do
  let bs = BC.pack "hello"
      rt = BS.toStrict (BS.fromStrict bs)
  print (rt == bs)
  print (BS.length rt)
  print (BC.unpack rt)
