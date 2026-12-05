module MVar where
import Control.Concurrent
import Control.Concurrent.MVar
import Control.Exception (BlockedIndefinitelyOnMVar(..), catch, mask_)
import Control.Monad (forM_, replicateM, void)
import Data.ByteString as BS (hPut, pack)
import Data.ByteString.Char8 as BS8 (lines, unpack)
import Data.IORef
import Data.List (sort)
import System.IO (FixIOException, fixIO, hClose, hGetContents, hLookAhead)
import System.IO.StringHandle (handleWriteToByteString, stringToHandle)

delay :: Int -> IO ()
delay i = loop i `seq` return ()

loop :: Int -> Int
loop i = if i == 0 then 0 else loop $! (i-1)

fun :: MVar Int -> IO ()
fun mv = do
  putStrLn "fun A"
  i <- takeMVar mv
  print i
  putStrLn "fun B"

main :: IO ()
main = do
  test1
  putStrLn "---"
  test2
  putStrLn "---"
  test3
  putStrLn "---"
  test4
  putStrLn "---"
  test5
  putStrLn "---"
  test6
  putStrLn "---"
  test7
  putStrLn "---"
  test8

test1 :: IO ()
test1 = do
  putStrLn "test1 A"
  mvar <- newEmptyMVar
  forkIO (fun mvar)
  putStrLn "test1 B"
  delay 100000
  putStrLn "test1 C"
  putMVar mvar 999
  putStrLn "test1 D"
  putMVar mvar 888
  putStrLn "test1 E"
  forkIO (delay 100000 >> fun mvar)
  putMVar mvar 777
  putStrLn "test1 F"
  delay 100000
  fun mvar
  delay 100000
  putStrLn "test1 G"

test2 :: IO ()
test2 = do
  mvar1 <- newEmptyMVar
  tryTakeMVar mvar1 >>= print
  putStrLn "test2 A"
  putMVar mvar1 (111::Int)
  putStrLn "test2 B"
  tryPutMVar mvar1 222 >>= print
  tryTakeMVar mvar1 >>= print
  tryPutMVar mvar1 333 >>= print

  mvar2 <- newMVar (333::Int)
  tryReadMVar mvar2 >>= print
  tryReadMVar mvar2 >>= print

-- Issue #586: 3+ forked putters on the same MVar
test3 :: IO ()
test3 = do
  mv <- newEmptyMVar
  forM_ [1..5 :: Int] $ \i -> forkIO $ putMVar mv i
  xs <- replicateM 5 (takeMVar mv)
  print xs

-- Issue #586: 3+ forked takers on the same MVar
test4 :: IO ()
test4 = do
  mv <- newEmptyMVar
  dones <- replicateM 5 newEmptyMVar
  forM_ dones $ \d -> forkIO $ takeMVar mv >>= putMVar d
  delay 100000
  forM_ [1..5 :: Int] $ \i -> putMVar mv i
  xs <- mapM takeMVar dones
  print xs

-- Direct handoff with multiple blocked readers and takers
test5 :: IO ()
test5 = do
  mv <- newEmptyMVar
  r1 <- newEmptyMVar
  r2 <- newEmptyMVar
  t1 <- newEmptyMVar
  t2 <- newEmptyMVar
  _ <- forkIO $ readMVar mv >>= putMVar r1
  _ <- forkIO $ readMVar mv >>= putMVar r2
  _ <- forkIO $ takeMVar mv >>= putMVar t1
  _ <- forkIO $ takeMVar mv >>= putMVar t2
  delay 100000
  putMVar mv (10 :: Int)
  putMVar mv 20
  vals <- mapM takeMVar [r1, r2, t1, t2]
  print vals

-- Async exceptions interacting with woken MVar waiters
test6 :: IO ()
test6 = do
  -- Killing a woken taker must not deadlock a second blocked taker
  mv1 <- newEmptyMVar
  done <- newEmptyMVar
  t1 <- forkIO $ void (takeMVar mv1)
  _  <- forkIO $ takeMVar mv1 >>= putMVar done
  delay 100000
  putMVar mv1 (1 :: Int)
  killThread t1
  putMVar mv1 2
  takeMVar done >>= print

  -- Killing a masked taker after putMVar hands it a value must not drop the value
  mv2 <- newEmptyMVar
  got <- newIORef (0 :: Int)
  t2 <- forkIO $ mask_ $ do
    x <- takeMVar mv2
    writeIORef got x
    putMVar mv2 x
  delay 100000
  putMVar mv2 42
  killThread t2
  readIORef got >>= print
  takeMVar mv2 >>= print

  -- Killing a woken putter must not deadlock a second blocked putter
  mv3 <- newMVar (0 :: Int)
  p1 <- forkIO $ putMVar mv3 1
  _  <- forkIO $ putMVar mv3 2
  delay 100000
  a <- takeMVar mv3
  killThread p1
  b <- takeMVar mv3
  c <- takeMVar mv3
  print (a, b, c)

-- pause_exec throws BlockedIndefinitelyOnMVar on deadlock (and fixIO catches it)
test7 :: IO ()
test7 = do
  mv <- newEmptyMVar :: IO (MVar Int)
  r1 <- (takeMVar mv >> return "ok")
        `catch` \ BlockedIndefinitelyOnMVar -> return "caught BlockedIndefinitelyOnMVar"
  putStrLn r1
  r2 <- fixIO (\ x -> x `seq` return (1 :: Int))
        `catch` \ (_ :: FixIOException) -> return (-1)
  putStrLn (if r2 == -1 then "caught FixIOException" else "unexpected")

-- Handle MVar locking: concurrent BS.hPut must not interleave, and hLookAhead/hGetContents must not deadlock
test8 :: IO ()
test8 = do
  let mkLine c = replicate 200 c ++ "\n"
      expected = [replicate 200 'A', replicate 200 'B', replicate 200 'C']
  out <- handleWriteToByteString $ \ h -> do
    dones <- replicateM 3 newEmptyMVar
    forM_ (zip "ABC" dones) $ \ (c, d) ->
      forkIO $ BS.hPut h (BS.pack (map (fromIntegral . fromEnum) (mkLine c))) >> putMVar d ()
    mapM_ takeMVar dones
  print (sort (map BS8.unpack (BS8.lines out)) == expected)

  h <- stringToHandle "xy\n"
  c1 <- hLookAhead h
  s <- hGetContents h
  length s `seq` hClose h
  print (c1, s)
