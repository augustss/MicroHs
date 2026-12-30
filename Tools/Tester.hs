module Tester(main) where
import Control.Exception
import Control.Monad
import Data.Maybe
import System.Directory
import System.Environment
import System.Exit
import System.IO
import System.Info(os)
import System.Process

data Executor = XMhs | XCC | XEmscripten | XTCC
  deriving (Eq, Show)

main :: IO ()
main = do
  args <- getArgs
  let (args', exec) =
        case args of
          "-temscripten":r -> (r, XEmscripten)
          "-ttcc":r -> (r, XTCC)
          "-tcc":r -> (r, XCC)
          _ -> (args, XMhs)
  file <- case args' of
    [f] -> return f
    _   -> error "Usage: tester [-t{emscripten,tcc}] FILE"
  tmhs <- fromMaybe "../bin/mhs +RTS -H10M -RTS -CR" <$> lookupEnv "TMHS"
  content <- readFile file
  let specs = parseTests (lines content)
  mapM_ (runOne tmhs exec) specs
  removeFileM tmpIn
  removeFileM tmpOut
  removeFileM tmpErr

tmpIn :: FilePath
tmpIn = "tester.in"

tmpOut :: FilePath
tmpOut = "tester.out"

tmpErr :: FilePath
tmpErr = "tester.err"

removeFileM :: FilePath -> IO ()
removeFileM fn = catch (removeFile fn) (\ (_ :: SomeException) -> return ())

type TestSpec = (String, FilePath, FilePath, FilePath, [String])

parseTests :: [String] -> [TestSpec]
parseTests = mapMaybe parseLine . zip [1 :: Int ..]
  where
    parseLine (n, line) =
      case words (takeWhile (/= '#') line) of
        []                                -> Nothing
        [prog]                            -> Just (prog,  "-",  prog ++ ".ref" , "-",      ["-r"])
        prog : oref : eref : iref : flags -> Just (prog', iref, sub oref,        sub eref, flags)
          where sub "=" = prog ++ ".ref"
                sub s   = s
                prog'   = if prog == "-" then "" else prog
        _                                 -> error $ "Bad test specification on line " ++ show n ++ ": " ++ line

readFileClean :: FilePath -> IO String
readFileClean fn = do
  s <- filter (/= '\r') <$> readFile fn
  seq (length s) (return s)

readRef :: FilePath -> IO String
readRef "-" = return ""
readRef fn  = readFileClean fn

runOne :: String -> Executor -> TestSpec -> IO ()
runOne _ exec ("", _, _, _, _) | exec /= XMhs = return ()   -- No program means interactive, don't run with emscripten
runOne tmhs exec (prog, inRef, outRef, errRef, flags) = do
  let runExe = if os == "windows" then "out.exe" else "./out.exe"
      xflags =
        case exec of
          XMhs        -> flags
          XEmscripten -> filter (/= "-r") flags ++ ["-temscripten", "-oout.js",  "&&", "node", "out.js"]
          XCC         -> filter (/= "-r") flags ++ [                "-oout.exe", "&&", runExe]
          XTCC        -> filter (/= "-r") flags ++ ["-ttcc",        "-oout.exe", "&&", runExe]
      cmd = [tmhs, prog, "-a"] ++ xflags
      cmd' = unwords $ cmd ++ ["<", tmpIn, ">", tmpOut, "2>", tmpErr]
  infile <- readRef inRef
  writeFile tmpIn infile
  putStrLn $ unwords cmd
  hFlush stdout
  rc <- system cmd'
  actOut <- readFileClean tmpOut
  actErr <- readFileClean tmpErr
  expOut <- readRef outRef
  expErr <- readRef errRef
  when (null expErr && rc /= ExitSuccess) $ do
    putStrLn $ "FAILED (exit code " ++ show rc ++ "): " ++ prog
    unless (null actOut) $ putStrLn $ "stdout:\n" ++ actOut
    unless (null actErr) $ putStrLn $ "stderr:\n" ++ actErr
    exitFailure
  when (actOut /= expOut) $ do
    putStrLn $ "FAILED stdout mismatch: " ++ prog
    putStrLn $ "expected:\n" ++ expOut
    putStrLn $ "actual:\n" ++ actOut
    exitFailure
  when (actErr /= expErr) $ do
    putStrLn $ "FAILED stderr mismatch: " ++ prog
    putStrLn $ "expected:\n" ++ expErr
    putStrLn $ "actual:\n" ++ actErr
    exitFailure
