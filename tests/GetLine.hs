module GetLine(main) where
import Control.Concurrent
import Control.Exception
import System.IO
import System.IO.Error

-- Check that reading a file with hGetLine until it fails gives the same
-- lines as 'lines' on the contents of the file.  As in GHC, a last line
-- that does not end in a newline is returned, and the end-of-file error
-- is raised by the call after it.

fn :: FilePath
fn = "getline.tmp"

-- Read lines until hGetLine fails.  Return the lines, and whether the
-- failure was the end-of-file error, and was raised again by one more call.
readLines :: Handle -> IO ([String], Bool)
readLines h = do
  r <- try (hGetLine h)
  case r of
    Right l -> do
      (ls, e) <- readLines h
      return (l : ls, e)
    Left e -> do
      r' <- try (hGetLine h)
      return ([], isEOFError e && either isEOFError (const False) r')

-- Run all cases, print the mismatches and how many there were.
check :: String -> [String] -> IO ()
check name cases = do
  bad <- mapM one cases
  let n = length (filter not bad)
  putStrLn (name ++ ": " ++ show (length cases) ++ " cases, " ++ show n ++ " mismatches")
  where
    one s = do
      writeFile fn s
      a <- withFile fn ReadMode readLines
      if a == (lines s, True) then return True else do
        putStrLn ("mismatch: " ++ show s)
        putStrLn ("  got: " ++ show a)
        return False

-- Empty files, empty lines, and files with and without a final newline.
structured :: [String]
structured =
  [ concat [ l ++ "\n" | l <- ls ] ++ end
  | ls <- [[], [""], ["", ""], ["a"], ["ab", "", "c"], [long], [long, "\955\128512", long]]
  , end <- ["", "a", "\955", "ab\r", long]
  ]
  where long = take 1000 (cycle "ab\955\128512 \r")

-- A random number generator that does not overflow a 32-bit Int
-- (Park and Miller, with Schrage's method).
next :: Int -> Int
next x = if t > 0 then t else t + 2147483647
  where (q, r) = x `quotRem` 127773
        t = 16807 * r - 2836 * q

-- Random strings: any length up to 300, with few or many newlines.
random :: [String]
random = take 300 (go (next 42))
  where
    go r0 =
      let r1 = next r0; r2 = next r1; r3 = next r2
          len = r1 `rem` 301
          dens = [2, 5, 30, 1000] !! (r2 `rem` 4)
      in  chars r3 len dens : go (next r3)
    chars :: Int -> Int -> Int -> String
    chars _ 0 _ = []
    chars r n dens =
      let r' = next r
          c | r' `rem` dens == 0 = '\n'
            | otherwise = "ab\955\128512\r" !! (r' `rem` 5)
      in  c : chars r' (n - 1) dens

-- hGetLine after hGetChar and hLookAhead, and hGetContents after hGetLine.
checkMixed :: IO ()
checkMixed = do
  writeFile fn "one\ntwo\nthree\nfour"
  r <- withFile fn ReadMode $ \ h -> do
    c1 <- hGetChar h
    l1 <- hGetLine h
    c2 <- hLookAhead h
    l2 <- hGetLine h
    l3 <- hGetLine h
    s <- hGetContents h
    length s `seq` return (c1, l1, c2, l2, l3, s)
  putStrLn ("mixed: " ++ show r)

-- A byte that is not UTF-8 is an error, but not the end-of-file error.
checkInvalid :: IO ()
checkInvalid = do
  withBinaryFile fn WriteMode $ \ h -> hPutStr h "ab\255cd\n"
  r <- withFile fn ReadMode $ \ h -> try (hGetLine h)
  putStrLn ("invalid byte: " ++ either (\ e -> "error, EOF=" ++ show (isEOFError e)) show r)

-- hGetLine fails on a handle that cannot be read.
checkUnreadable :: IO ()
checkUnreadable = do
  r1 <- withFile fn WriteMode fails
  writeFile fn "one\ntwo\n"
  h2 <- openFile fn ReadMode
  hClose h2
  r2 <- fails h2
  h3 <- openFile fn ReadMode
  s <- hGetContents h3
  r3 <- fails h3
  length s `seq` return ()      -- read to the end, which closes h3
  putStrLn ("write-only, closed, semi-closed: " ++ show (r1, r2, r3))
  where
    fails h = either (\ (_ :: SomeException) -> "fails") show <$> try (hGetLine h)

-- Two threads that read lines from the same handle must each get whole
-- lines: hGetLine holds the handle's lock until the line is complete.
checkConcurrentLines :: IO ()
checkConcurrentLines = do
  let lineA = replicate 40 'a'
      lineB = replicate 40 'b'
      n = 1000
  writeFile fn (concat (replicate n (lineA ++ "\n" ++ lineB ++ "\n")))
  d1 <- newEmptyMVar
  d2 <- newEmptyMVar
  withFile fn ReadMode $ \ h -> do
    _ <- forkIO $ readLines h >>= putMVar d1
    _ <- forkIO $ readLines h >>= putMVar d2
    (ls1, _) <- takeMVar d1
    (ls2, _) <- takeMVar d2
    let ls = ls1 ++ ls2
        ok = length ls == 2 * n && all (\ l -> l == lineA || l == lineB) ls
    putStrLn ("concurrent lines: " ++ show ok)

-- A thread that is killed in the middle of a line must release the
-- handle's lock, so that the handle can still be read.
checkAsyncKill :: IO ()
checkAsyncKill = do
  writeFile fn (replicate 100000 'x' ++ "\nlast")
  started <- newEmptyMVar
  done <- newEmptyMVar
  withFile fn ReadMode $ \ h -> do
    tid <- forkIO $
      catch (putMVar started () >> hGetLine h >> putMVar done False)
            (\ (e :: SomeException) -> putMVar done (fromException e == Just ThreadKilled))
    takeMVar started
    killThread tid
    killed <- takeMVar done
    (ls, _) <- readLines h
    putStrLn ("async kill: killed=" ++ show killed ++ ", last line=" ++ show (last ls))

main :: IO ()
main = do
  check "structured" structured
  check "random" random
  checkMixed
  checkInvalid
  checkUnreadable
  checkConcurrentLines
  checkAsyncKill
