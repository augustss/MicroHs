-- See LICENSE file for full license.
-- | LSP base protocol: messages framed by a Content-Length header.
module LSP.Transport(
  readMessage,
  writeMessage,
  ) where
import Control.Exception
import Data.Char
import System.IO
import LSP.JSON

-- | Read one message.  Returns Nothing at end of input.
-- The headers are ASCII lines ending in CR LF, followed by an empty line;
-- the body is Content-Length bytes of UTF-8.
readMessage :: Handle -> IO (Maybe (Either String JSON))
readMessage h = do
  mhdrs <- readHeaders h
  case mhdrs of
    Nothing -> return Nothing
    Just hdrs ->
      case lookup "content-length" hdrs >>= readNat of
        Nothing -> return (Just (Left ("bad message headers: " ++ show hdrs)))
        Just n -> do
          mbody <- tryAny (readBytes h n)
          case mbody of
            Nothing -> return Nothing
            Just body ->
              case parseJSON body of
                Nothing -> return (Just (Left ("bad JSON: " ++ take 200 body)))
                Just j  -> return (Just (Right j))

readHeaders :: Handle -> IO (Maybe [(String, String)])
readHeaders h = loop []
  where
    loop acc = do
      ml <- tryAny (hGetLine h)
      case ml of
        Nothing -> return Nothing
        Just l0 ->
          case filter (/= '\r') l0 of
            "" | null acc  -> loop acc               -- tolerate stray empty lines
               | otherwise -> return (Just acc)
            l -> let (k, v) = break (== ':') l
                 in  loop ((map toLower (trim k), trim (drop 1 v)) : acc)
    trim = dropWhile isSpace . reverse . dropWhile isSpace . reverse

readNat :: String -> Maybe Int
readNat s | not (null s) && all isDigit s = Just (read s)
          | otherwise = Nothing

-- The standard handles decode UTF-8, so read characters until
-- they add up to the right number of bytes.
readBytes :: Handle -> Int -> IO String
readBytes h = go []
  where
    go acc n | n <= 0 = return (reverse acc)
             | otherwise = do
                 c <- hGetChar h
                 go (c : acc) (n - utf8Length c)
    utf8Length c | o < 0x80    = 1
                 | o < 0x800   = 2
                 | o < 0x10000 = 3
                 | otherwise   = 4
      where o = ord c

tryAny :: IO a -> IO (Maybe a)
tryAny io = do
  r <- try io
  case r of
    Left e -> const (return Nothing) (e :: SomeException)
    Right a -> return (Just a)

-- | Write one message.  The rendered JSON is ASCII, so the
-- number of characters is the number of bytes.
writeMessage :: Handle -> JSON -> IO ()
writeMessage h j = do
  let body = renderJSON j
  hPutStr h ("Content-Length: " ++ show (length body) ++ "\r\n\r\n" ++ body)
  hFlush h
