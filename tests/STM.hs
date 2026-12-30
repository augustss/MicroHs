module STM where
import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception (BlockedIndefinitelyOnSTM(..), ErrorCall(..), SomeException, catch)
import Control.Monad (forM_, forever, replicateM, replicateM_, unless)

main :: IO ()
main = do
  -- 1. Basic TVar operations
  tv <- newTVarIO (10 :: Int)
  v0 <- readTVarIO tv
  v1 <- atomically $ do
    modifyTVar' tv (+ 5)
    old <- swapTVar tv 42
    cur <- readTVar tv
    return (old, cur)
  print (v0, v1)

  -- 2. retry + wakeup
  sig <- newTVarIO False
  done <- newEmptyMVar
  _ <- forkIO $ do
    x <- atomically $ do
      b <- readTVar sig
      unless b retry
      readTVar tv
    putMVar done x
  threadDelay 20000
  atomically $ writeTVar sig True
  takeMVar done >>= print

  -- 3. orElse rollback and nested orElse
  a <- newTVarIO (1 :: Int)
  b <- newTVarIO (2 :: Int)
  r3 <- atomically $ do
    x <- orElse (writeTVar a 99 >> retry) (readTVar a)
    y <- orElse (orElse (writeTVar b 88) (return ()) >> retry) (readTVar b)
    return (x, y)
  print r3

  -- 4. throwSTM rolls back transaction and releases locks
  r4 <- atomically (writeTVar a 777 >> throwSTM (ErrorCall "boom") :: STM Int)
        `catch` \ (e :: SomeException) -> return (-1)
  va4 <- readTVarIO a
  print (r4, va4)

  -- 5. throwSTM inside left branch of orElse propagates (does not crash)
  r5 <- atomically (orElse (writeTVar a 555 >> throwSTM (ErrorCall "left")) (return 0) :: STM Int)
        `catch` \ (_ :: ErrorCall) -> return (-2)
  va5 <- readTVarIO a
  print (r5, va5)

  -- 6. catchSTM rolls back failing sub-transaction while preserving outer writes
  r6 <- atomically $ do
    writeTVar a 100
    catchSTM
      (writeTVar a 200 >> throwSTM (ErrorCall "inner"))
      (\ (_ :: ErrorCall) -> readTVar a)
  print r6

  -- 7. BlockedIndefinitelyOnSTM on deadlocked retry
  r7 <- atomically (retry :: STM Int)
        `catch` \ BlockedIndefinitelyOnSTM -> return (-3)
  print r7

  -- 8. Concurrent transfers preserve total sum
  acc1 <- newTVarIO (100 :: Int)
  acc2 <- newTVarIO (100 :: Int)
  dones <- replicateM 4 newEmptyMVar
  forM_ (zip [1..4 :: Int] dones) $ \ (i, d) -> forkIO $ do
    replicateM_ 20 $ atomically $ do
      let (from, to) = if even i then (acc1, acc2) else (acc2, acc1)
      x <- readTVar from
      writeTVar from (x - 1)
      y <- readTVar to
      writeTVar to (y + 1)
    putMVar d ()
  mapM_ takeMVar dones
  total <- atomically $ (+) <$> readTVar acc1 <*> readTVar acc2
  print total

  -- 9. TMVar / TQueue sanity
  tmv <- newEmptyTMVarIO
  tq <- newTQueueIO
  atomically $ do
    putTMVar tmv (7 :: Int)
    writeTQueue tq (8 :: Int)
  (p, q) <- atomically $ (,) <$> takeTMVar tmv <*> readTQueue tq
  print (p, q)

  -- 10. Killing a thread mid-transaction must not leak TVar locks
  ktvs <- replicateM 4 (newTVarIO (0 :: Int))
  let kbump = atomically $ forM_ ktvs $ \ t -> readTVar t >>= writeTVar t . (+ 1)
  forM_ [1 .. 50 :: Int] $ \ i -> do
    tid <- forkIO (forever kbump)
    threadDelay (i `rem` 5 * 100)
    killThread tid
    kbump
  putStrLn "kill ok"
