module System.Process(
  callCommand,
  callProcess,
  rawSystem,
  system,
  readProcess,
  readProcessWithExitCode,
  ) where
import qualified Prelude(); import MiniPrelude
import Control.Exception(bracket)
import Data.Bits((.&.), shiftR)
import Foreign.C.String
import System.Directory(getTemporaryDirectory, removeFile)
import System.Exit
import System.IO.Base

foreign import ccall unsafe "system" systemc :: CString -> IO Int

callCommand :: String -> IO ()
callCommand cmd = do
  rc <- system cmd
  case rc of
    ExitSuccess -> return ()
    ExitFailure r -> error $ "callCommand: failed " ++ show r ++ ", cmd=\n" ++ show cmd

callProcess :: FilePath -> [String] -> IO ()
callProcess cmd args = callCommand (buildCmd cmd args [])

rawSystem :: String -> [String] -> IO ExitCode
rawSystem cmd args = system (buildCmd cmd args [])

system :: String -> IO ExitCode
system cmd = decodeExitCode <$> withCAString cmd systemc

-- C's system() returns the exit code directly on Windows,
-- and a POSIX waitpid status word on Unix.
decodeExitCode :: Int -> ExitCode
decodeExitCode 0 = ExitSuccess
decodeExitCode r
  | _isWindows  = ExitFailure r
  | r < 0       = ExitFailure r
  | sig == 0    = ExitFailure (if code == 0 then r else code)
  | sig /= 0x7f = ExitFailure (-sig)
  | otherwise   = ExitFailure r
  where
    sig  = r .&. 0x7f
    code = (r `shiftR` 8) .&. 0xff

-- Quote an argument for the platform shell.
quoteArg :: String -> String
quoteArg | _isWindows = quoteWin
         | otherwise  = quoteUnix

quoteUnix :: String -> String
quoteUnix s = '\'' : concatMap esc s ++ "'"
  where
    esc '\'' = "'\\''"
    esc c    = [c]

quoteWin :: String -> String
quoteWin s = '"' : go 0 s
  where
    go n []       = replicate (2 * n) '\\' ++ "\""
    go n ('\\':r) = go (n + 1) r
    go n ('"':r)  = replicate (2 * n + 1) '\\' ++ '"' : go 0 r
    go n (c:r)    = replicate n '\\' ++ c : go 0 r

needsWinQuote :: String -> Bool
needsWinQuote "" = True
needsWinQuote s  = any (`elem` " \t\n\v\"&<>()@^|") s

quoteCmd :: String -> String
quoteCmd cmd
  | _isWindows = if needsWinQuote cmd then quoteWin cmd else cmd
  | otherwise  = quoteUnix cmd

-- On Windows, cmd.exe /c strips the first and last '"' when the command line
-- starts with '"' (and has >2 quotes or shell metacharacters).  Wrapping in
-- an outer pair of quotes ensures cmd.exe strips only our wrapper.
wrapWin :: String -> String
wrapWin s@('"':_) = '"' : s ++ "\""
wrapWin s         = s

buildCmd :: FilePath -> [String] -> [String] -> String
buildCmd cmd args redirs =
  let body = unwords (quoteCmd cmd : map quoteArg args ++ redirs)
  in if _isWindows then wrapWin body else body

withTempFile :: FilePath -> String -> (FilePath -> Handle -> IO a) -> IO a
withTempFile tmpDir tmpl act =
  bracket (openTempFile tmpDir tmpl)
          (\ (fn, h) -> hClose h >> removeFile fn)
          (uncurry act)

readFileStrict :: FilePath -> IO String
readFileStrict fn = do
  s <- readFile fn
  seq (length s) (return s)

-- An approximation of readProcess
readProcess :: FilePath -> [String] -> String -> IO String
readProcess cmd args sin = do
  tmpDir <- getTemporaryDirectory
  withTempFile tmpDir "in.txt" $ \ fin hin -> do
    hPutStr hin sin
    hClose hin
    withTempFile tmpDir "out.txt" $ \ fout hout -> do
      hClose hout
      callCommand $ buildCmd cmd args ["<" ++ quoteArg fin, ">" ++ quoteArg fout]
      readFileStrict fout

-- An approximation of readProcessWithExitCode
readProcessWithExitCode :: FilePath -> [String] -> String -> IO (ExitCode, String, String)
readProcessWithExitCode cmd args sin = do
  tmpDir <- getTemporaryDirectory
  withTempFile tmpDir "in.txt" $ \ fin hin -> do
    hPutStr hin sin
    hClose hin
    withTempFile tmpDir "out.txt" $ \ fout hout -> do
      hClose hout
      withTempFile tmpDir "err.txt" $ \ ferr herr -> do
        hClose herr
        rc <- system $ buildCmd cmd args ["<" ++ quoteArg fin, ">" ++ quoteArg fout, "2>" ++ quoteArg ferr]
        out <- readFileStrict fout
        err <- readFileStrict ferr
        return (rc, out, err)
