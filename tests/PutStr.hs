module PutStr(main) where
import Control.Concurrent
import Control.Exception
import System.IO
import System.IO.Unsafe(unsafePerformIO)

-- Check that hPutStr/hPutStrLn write the expected characters and throw
-- the same exception as writing one character at a time.  For buffered
-- handles, as in GHC, uncommitted characters in a chunk that throws a
-- pure exception are discarded; with NoBuffering they are still written.

-- What can go wrong in the string, and at which position.
data Bad = None | Err Int | Spine Int | Surr Int
  deriving (Show)

-- A string of the given length, with newlines at the given positions.
-- It is built anew on every use, so that an error is never re-evaluated.
mkString :: Int -> [Int] -> Bad -> String
mkString len nls bad = spoil bad [ if i `elem` nls then '\n' else pool !! (i `rem` 4) | i <- [0 .. len - 1] ]
  where pool = "ab\955\128512"

spoil :: Bad -> String -> String
spoil None      s = s
spoil (Err e)   s = [ if i == e then error "boom" else c | (i, c) <- zip [0 ..] s ]
spoil (Surr e)  s = [ if i == e then '\xD800' else c | (i, c) <- zip [0 ..] s ]
spoil (Spine e) s = take e s ++ error "spine"

fn :: FilePath
fn = "putstr.tmp"

-- Write a string with put, then return what was written and the exception.
run :: (Handle -> String -> IO ()) -> (() -> String) -> IO (String, String)
run put mk = do
  r <- withFile fn WriteMode $ \ h -> try (put h (mk ()))
  out <- withFile fn ReadMode $ \ h -> do
    s <- hGetContents h
    length s `seq` return s
  return (out, either (\ e -> show (e :: SomeException)) (const "") r)

-- The reference: one character at a time, as hPutStr used to do.
refPutStr :: Handle -> String -> IO ()
refPutStr h = mapM_ (hPutChar h)

refPutStrLn :: Handle -> String -> IO ()
refPutStrLn h s = refPutStr h s >> hPutChar h '\n'

-- The prefix of complete chunks (up to 512 chars, ending after '\n').
completeChunks :: String -> String
completeChunks = go (512 :: Int) []
  where
    go _ _   [] = []
    go n acc (c:cs)
      | c == '\n' || n <= 1 = reverse (c:acc) ++ go 512 [] cs
      | otherwise           = go (n - 1) (c:acc) cs

isPureErr :: Bad -> Bool
isPureErr (Err _)   = True
isPureErr (Spine _) = True
isPureErr _         = False

-- Run all cases, print the mismatches and return how many there were.
check :: String -> Bool -> (Handle -> String -> IO ()) -> (Handle -> String -> IO ()) -> [(String, Bad, () -> String)] -> IO ()
check name buffered ref put cases = do
  bad <- mapM one cases
  let n = length (filter not bad)
  putStrLn (name ++ ": " ++ show (length cases) ++ " cases, " ++ show n ++ " mismatches")
  where
    one (d, kind, mk) = do
      (ea, errA) <- run ref mk
      b <- run put mk
      let a = (if buffered && isPureErr kind then completeChunks ea else ea, errA)
      if a == b then return True else do
        putStrLn ("mismatch: " ++ d)
        putStrLn ("  expected: " ++ show (length (fst a)) ++ " chars, " ++ show (snd a))
        putStrLn ("  got:      " ++ show (length (fst b)) ++ " chars, " ++ show (snd b))
        return False

-- Lengths and positions around the chunk size, 512.
structured :: [(String, Bad, () -> String)]
structured =
  [ mk len nls bad | len <- lens, nls <- nlOpts len, bad <- [None] ] ++
  [ mk len nls bad | len <- lens, nls <- [[], every80 len, [511]], bad <- badOpts len ]
  where
    lens = [0, 1, 2, 511, 512, 513, 1023, 1024, 1025, 1537]
    poss len = filter (< len) [0, 1, 510, 511, 512, 513, 1022, 1023, 1024]
    every80 len = [79, 159 .. len - 1]
    nlOpts len = [] : every80 len : [ [p] | p <- poss len ]
    badOpts len = [ k p | k <- [Err, Spine, Surr], p <- poss len ]
    mk len nls bad = (show (len, nls, bad), bad, \ _ -> mkString len nls bad)

-- A random number generator that does not overflow a 32-bit Int
-- (Park and Miller, with Schrage's method).
next :: Int -> Int
next x = if t > 0 then t else t + 2147483647
  where (hi, lo) = x `quotRem` 127773
        t = 16807 * lo - 2836 * hi

-- Random strings: any length up to 1600, with few or many newlines,
-- and sometimes an error or a surrogate at a random position.
random :: [(String, Bad, () -> String)]
random = take 300 (go (next 42))
  where
    go r0 =
      let r1 = next r0; r2 = next r1; r3 = next r2; r4 = next r3
          len = r1 `rem` 1600
          dens = [3, 40, 600] !! (r2 `rem` 3)
          pos = if len == 0 then 0 else r4 `rem` len
          bad | len == 0 = None
              | otherwise = [None, None, None, Err pos, Spine pos, Surr pos] !! (r3 `rem` 6)
          d = show (r0, len, dens, bad)
      in  (d, bad, \ _ -> spoil bad (chars r4 len dens)) : go r4
    chars _ 0 _ = []
    chars r n dens =
      let r' = next r
          c | r' `rem` dens == 0 = '\n'
            | otherwise = "ab \955\128512" !! (r' `rem` 5)
      in  c : chars r' (n - 1) dens

-- An async exception while evaluating a chunk must propagate immediately
-- without falling back to writing the string one character at a time.
checkAsyncKill :: IO ()
checkAsyncKill = do
  started <- newEmptyMVar
  never <- newEmptyMVar
  done <- newEmptyMVar
  let badChar = unsafePerformIO (putMVar started () >> takeMVar never >> return 'b')
  tid <- forkIO $
    catch (withFile fn WriteMode $ \ h -> hSetBuffering h LineBuffering >> hPutStr h ('a' : badChar : repeat 'c'))
          (\ (e :: SomeException) -> putMVar done (fromException e == Just ThreadKilled))
  takeMVar started
  killThread tid
  killed <- takeMVar done
  out <- withFile fn ReadMode $ \ h -> do
    s <- hGetContents h
    length s `seq` return s
  putStrLn ("async kill: killed=" ++ show killed ++ ", written=" ++ show (length out))

-- Concurrent hPutStrLn on a buffered handle must keep each short line and
-- its trailing newline together under one lock.
checkConcurrentLines :: IO ()
checkConcurrentLines = do
  let lineA = replicate 40 'a'
      lineB = replicate 40 'b'
      n = 50
  d1 <- newEmptyMVar
  d2 <- newEmptyMVar
  withFile fn WriteMode $ \ h -> do
    _ <- forkIO $ mapM_ (\ _ -> hPutStrLn h lineA >> yield) [1 .. n :: Int] >> putMVar d1 ()
    _ <- forkIO $ mapM_ (\ _ -> hPutStrLn h lineB >> yield) [1 .. n :: Int] >> putMVar d2 ()
    takeMVar d1
    takeMVar d2
  ls <- lines <$> readFile fn
  let ok = length ls == 2 * n && all (\ l -> l == lineA || l == lineB) ls
  putStrLn ("concurrent lines: " ++ show ok)

main :: IO ()
main = do
  check "structured" True refPutStr hPutStr structured
  check "random" True refPutStr hPutStr random
  check "structured ln" True refPutStrLn hPutStrLn structured
  check "random ln" True refPutStrLn hPutStrLn random
  check "unbuffered" False refPutStr (\ h s -> hSetBuffering h NoBuffering >> hPutStr h s) (take 40 random)
  checkAsyncKill
  checkConcurrentLines
