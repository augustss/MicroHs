module MVar where
import Control.Concurrent
import Control.Concurrent.MVar
import Control.Exception (mask_)
import Control.Monad (forM_, replicateM)
import Data.IORef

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
  t1 <- forkIO $ takeMVar mv1 >>= \_ -> return ()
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
