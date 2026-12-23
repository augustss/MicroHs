module Data.Text.Lazy.IO(
  -- * File-at-a-time operations
  readFile,
  writeFile,
  appendFile,
  -- * Operations on handles
  hGetContents,
  hGetLine,
  hPutStr,
  hPutStrLn,
  -- * Special cases for standard input and output
  interact,
  getContents,
  getLine,
  putStr,
  putStrLn,
  ) where
import Prelude hiding (readFile, writeFile, appendFile, getContents, getLine, putStr, putStrLn, interact)
import qualified Data.Text.IO as TIO
import Data.Text.Lazy(Text, foldrChunks, pack)
import qualified System.IO.Base as IO

readFile :: FilePath -> IO Text
readFile fn = IO.openFile fn IO.ReadMode >>= hGetContents

writeFile :: FilePath -> Text -> IO ()
writeFile fn t = IO.withFile fn IO.WriteMode (`hPutStr` t)

appendFile :: FilePath -> Text -> IO ()
appendFile fn t = IO.withFile fn IO.AppendMode (`hPutStr` t)

hGetContents :: IO.Handle -> IO Text
hGetContents h = pack <$> IO.hGetContents h

hGetLine :: IO.Handle -> IO Text
hGetLine h = pack <$> IO.hGetLine h

hPutStr :: IO.Handle -> Text -> IO ()
hPutStr h = foldrChunks (\ c next -> TIO.hPutStr h c >> next) (return ())

hPutStrLn :: IO.Handle -> Text -> IO ()
hPutStrLn h t = hPutStr h t >> IO.hPutChar h '\n'

interact :: (Text -> Text) -> IO ()
interact f = getContents >>= putStr . f

getContents :: IO Text
getContents = hGetContents IO.stdin

getLine :: IO Text
getLine = hGetLine IO.stdin

putStr :: Text -> IO ()
putStr = hPutStr IO.stdout

putStrLn :: Text -> IO ()
putStrLn = hPutStrLn IO.stdout
