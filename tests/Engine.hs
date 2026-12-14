-- Concurrent MicroHs engines (Mhs.Engine).
module Engine(main) where
import Control.Concurrent
import Control.Exception(BlockedIndefinitelyOnMVar(..), SomeException, catch, try)
import Control.Monad(forM, forM_, replicateM)
import Data.ByteString(ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.List(sort)
import Mhs.Engine
import System.Environment(getArgs, getProgName)
import System.Exit(ExitCode(..), exitWith)
import System.IO(hFlush, hIsReadable, hIsWritable, stdin, stdout, stderr)
import System.IO.Serialize(writeSerializedBS)
import System.Timeout(timeout)

assertEq :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEq msg want got =
  if want == got then return ()
  else error ("FAIL " ++ msg ++ ": want " ++ show want ++ ", got " ++ show got)

-- Poll until an engine has exited and been removed from the registry.
waitGone :: EngineId -> IO ()
waitGone eid = go (0 :: Int)
  where
    go n = do
      alive <- trySendEngine eid BS.empty
      if not alive then return ()
      else if n > 5000 then error ("TIMEOUT waiting for " ++ show eid)
      else do threadDelay 1000; go (n + 1)

-- 1. Std handle serialization after parent I/O: child uses stdin, stdout, stderr.
childStdio :: EngineId -> IO ()
childStdio parent = do
  rIn  <- hIsReadable stdin
  wOut <- hIsWritable stdout
  wErr <- hIsWritable stderr
  assertEq "child std handles" (True, True, True) (rIn, wOut, wErr)
  putStrLn "child-stdout"
  hFlush stdout
  hFlush stderr
  sendEngine parent (BS8.pack "stdio-done")

-- 2. Ping-pong waking a sleeping engine with no timers or FDs.
childPingPong :: EngineId -> IO ()
childPingPong parent = do
  msg <- receive
  assertEq "ping" (BS8.pack "ping") msg
  sendEngine parent (BS8.pack "pong")

-- 3. Pre-queued FIFO messages including empty and large ByteStrings.
childPreQueued :: EngineId -> IO ()
childPreQueued parent = do
  ms <- replicateM 5 receive
  assertEq "preq-0" (BS8.pack "m0") (ms !! 0)
  assertEq "preq-1" BS.empty (ms !! 1)
  assertEq "preq-2" (BS8.pack "m2") (ms !! 2)
  assertEq "preq-3" (BS.replicate 5000 0x42) (ms !! 3)
  assertEq "preq-4" (BS8.pack "m4") (ms !! 4)
  sendEngine parent (BS8.pack "preq-ok")

-- 4. Custom & default program arguments.
childArgs :: EngineId -> IO ()
childArgs parent = do
  prog <- getProgName
  args <- getArgs
  sendEngine parent (BS8.pack (prog ++ "|" ++ show args))

-- 5. Reusable serialized ByteString via newEngineFromBS.
childReportId :: EngineId -> IO ()
childReportId parent = do
  me <- myEngineId
  sendEngine parent (BS8.pack (show me))

-- 6. exitWith ExitSuccess / ExitFailure in child engine.
childExit :: EngineId -> ExitCode -> IO ()
childExit parent ec = do
  sendEngine parent (BS8.pack "before-exit")
  exitWith ec

-- 7. Uncaught exception in child engine.
childBoom :: EngineId -> IO ()
childBoom parent = do
  sendEngine parent (BS8.pack "before-boom")
  error "child boom"

-- 8. Runtime ERR: stack overflow.
deepSum :: Int -> Int
deepSum 0 = 0
deepSum n = 1 + deepSum (n - 1)

childStackOverflow :: IO ()
childStackOverflow = do
  _ <- myEngineId
  if deepSum 100000 == 0 then error "zero" else return ()

-- 9. Runtime ERR: heap exhausted.
buildList :: Int -> [Int] -> [Int]
buildList 0 acc = acc
buildList n acc = let x = n : acc in seq x (buildList (n - 1) x)

childHeapExhausted :: IO ()
childHeapExhausted = do
  _ <- myEngineId
  let xs = buildList 20000 []
  if length xs == 0 then error "zero" else return ()

-- 10. timeout and killThread on receive.
childTimeoutKill :: EngineId -> IO ()
childTimeoutKill parent = do
  r1 <- timeout 20000 receive
  assertEq "timeout Nothing" Nothing r1
  sendEngine parent (BS8.pack "ready-fast")
  r2 <- timeout 2000000 receive
  assertEq "timeout Just" (Just (BS8.pack "fast")) r2
  caught <- newEmptyMVar
  tid <- forkIO $
    (receive >> putMVar caught "unexpected")
      `catch` (\(_ :: SomeException) -> putMVar caught "killed")
  threadDelay 10000
  killThread tid
  c <- takeMVar caught
  assertEq "killed receiver" "killed" c
  sendEngine parent (BS8.pack "tk-ok")

-- 11. Deadlock detection: plain and dynamic (after killing the only receiver).
childPlainDeadlock :: EngineId -> IO ()
childPlainDeadlock parent = do
  mv <- newEmptyMVar :: IO (MVar Int)
  res <- (takeMVar mv >> return "no")
           `catch` (\BlockedIndefinitelyOnMVar -> return "caught-deadlock")
  sendEngine parent (BS8.pack res)

childDynamicDeadlock :: EngineId -> IO ()
childDynamicDeadlock parent = do
  regMv <- newEmptyMVar :: IO (MVar Int)
  tid <- forkIO $ (receive >> return ()) `catch` (\(_ :: SomeException) -> return ())
  _ <- forkIO $ do
    threadDelay 15000
    killThread tid
  res <- (takeMVar regMv >> return "no")
           `catch` (\BlockedIndefinitelyOnMVar -> return "dynamic-deadlock")
  sendEngine parent (BS8.pack res)

-- 12. CPU-busy sibling + 3 concurrent receivers (yield pumps mailbox).
busyLoop :: Int -> Int -> Int
busyLoop 0 acc = acc
busyLoop n acc = busyLoop (n - 1) (acc + (n `rem` 7))

childBusyReceivers :: EngineId -> IO ()
childBusyReceivers parent = do
  resMv <- newEmptyMVar
  _ <- forkIO $ do
    let s = busyLoop 400000 0
    if s < 0 then error "neg" else return ()
  forM_ [1 .. 3 :: Int] $ \_ ->
    forkIO $ receive >>= putMVar resMv
  got <- replicateM 3 (takeMVar resMv)
  sendEngine parent (BS8.pack (unwords (sort (map BS8.unpack got))))

-- 13. Multi-engine fan-out/fan-in FIFO worker.
childWorker :: EngineId -> Int -> IO ()
childWorker parent idx = do
  let go k acc
        | k == 50 = return acc
        | otherwise = do
            m <- receive
            let want = BS8.pack (show idx ++ ":" ++ show k)
            assertEq ("worker " ++ show idx ++ " seq " ++ show k) want m
            go (k + 1) (acc + k)
  total <- go (0 :: Int) (0 :: Int)
  sendEngine parent (BS8.pack ("w" ++ show idx ++ "=" ++ show total))

main :: IO ()
main = do
  me <- myEngineId
  putStrLn ("main: " ++ show me)
  hFlush stdout

  -- Invalid params throw InvalidEngineParams.
  eNegH <- try (newEngine defaultEngineParams { heapSize = -1 } (return ())) :: IO (Either EngineException EngineId)
  putStrLn ("neg-heap: " ++ case eNegH of Left (InvalidEngineParams _) -> "ok"; _ -> show eNegH)
  eNegS <- try (newEngine defaultEngineParams { stackSize = -1 } (return ())) :: IO (Either EngineException EngineId)
  putStrLn ("neg-stack: " ++ case eNegS of Left (InvalidEngineParams _) -> "ok"; _ -> show eNegS)

  -- Self-send and tryReceive.
  assertEq "empty tryReceive" Nothing =<< tryReceive
  sendEngine me (BS8.pack "self1")
  sendEngine me (BS8.pack "self2")
  assertEq "self1" (Just (BS8.pack "self1")) =<< tryReceive
  assertEq "self2" (Just (BS8.pack "self2")) =<< tryReceive
  assertEq "empty again" Nothing =<< tryReceive
  putStrLn "self-send: ok"
  hFlush stdout

  -- 1. Std handle serialization after parent already evaluated stdin/stdout/stderr.
  pIn  <- hIsReadable stdin
  pOut <- hIsWritable stdout
  pErr <- hIsWritable stderr
  assertEq "parent std handles" (True, True, True) (pIn, pOut, pErr)
  eStd <- newEngine defaultEngineParams (childStdio me)
  assertEq "stdio" (BS8.pack "stdio-done") =<< receive
  waitGone eStd

  -- 2. Ping-pong waking a sleeping engine.
  ePing <- newEngine defaultEngineParams (childPingPong me)
  threadDelay 20000
  sendEngine ePing (BS8.pack "ping")
  assertEq "pong" (BS8.pack "pong") =<< receive
  waitGone ePing
  eDead <- try (sendEngine ePing (BS8.pack "late")) :: IO (Either EngineException ())
  putStrLn ("ping-pong: " ++ case eDead of Left (EngineNotFound eid) | eid == ePing -> "ok"; _ -> show eDead)

  -- 3. Pre-queued FIFO messages.
  ePre <- newEngine defaultEngineParams (childPreQueued me)
  sendEngine ePre (BS8.pack "m0")
  sendEngine ePre BS.empty
  sendEngine ePre (BS8.pack "m2")
  sendEngine ePre (BS.replicate 5000 0x42)
  sendEngine ePre (BS8.pack "m4")
  assertEq "preq" (BS8.pack "preq-ok") =<< receive
  waitGone ePre
  putStrLn "pre-queued: ok"

  -- 4. Custom and default engineArgs.
  eArg1 <- newEngine defaultEngineParams { engineArgs = ["worker", "a", "b"] } (childArgs me)
  sArg1 <- receive
  waitGone eArg1
  eArg2 <- newEngine defaultEngineParams (childArgs me)
  sArg2 <- receive
  waitGone eArg2
  putStrLn ("args: " ++ BS8.unpack sArg1 ++ " / " ++ BS8.unpack sArg2)

  -- 5. newEngineFromBS reusing serialized code.
  codeId <- writeSerializedBS (childReportId me)
  eId1 <- newEngineFromBS defaultEngineParams codeId
  rId1 <- receive
  waitGone eId1
  eId2 <- newEngineFromBS defaultEngineParams codeId
  rId2 <- receive
  waitGone eId2
  assertEq "id1" (BS8.pack (show eId1)) rId1
  assertEq "id2" (BS8.pack (show eId2)) rId2
  assertEq "monotonic ids" True (me < eId1 && eId1 < eId2)
  putStrLn "from-bs: ok"

  -- 6. exitWith ExitSuccess and ExitFailure.
  eExOk <- newEngine defaultEngineParams (childExit me ExitSuccess)
  assertEq "before exit ok" (BS8.pack "before-exit") =<< receive
  waitGone eExOk
  eExFail <- newEngine defaultEngineParams (childExit me (ExitFailure 7))
  assertEq "before exit fail" (BS8.pack "before-exit") =<< receive
  waitGone eExFail
  putStrLn "exit-with: ok"

  -- 7-9. Uncaught exception and runtime/startup ERRs only stop the child engine.
  eBoom <- newEngine defaultEngineParams (childBoom me)
  assertEq "before boom" (BS8.pack "before-boom") =<< receive
  waitGone eBoom
  eSO <- newEngine defaultEngineParams { stackSize = 200 } childStackOverflow
  waitGone eSO
  eHE <- newEngine defaultEngineParams { heapSize = 12000 } childHeapExhausted
  waitGone eHE
  eBad <- newEngineFromBS defaultEngineParams (BS8.pack "zbad")
  waitGone eBad
  putStrLn "child-errors: ok"

  -- 10. timeout and killThread on receive.
  eTK <- newEngine defaultEngineParams (childTimeoutKill me)
  assertEq "ready-fast" (BS8.pack "ready-fast") =<< receive
  threadDelay 15000
  sendEngine eTK (BS8.pack "fast")
  assertEq "tk-ok" (BS8.pack "tk-ok") =<< receive
  waitGone eTK
  putStrLn "timeout-kill: ok"

  -- 11. Deadlock detection (plain and dynamic).
  eDL1 <- newEngine defaultEngineParams (childPlainDeadlock me)
  assertEq "plain deadlock" (BS8.pack "caught-deadlock") =<< receive
  waitGone eDL1
  eDL2 <- newEngine defaultEngineParams (childDynamicDeadlock me)
  assertEq "dynamic deadlock" (BS8.pack "dynamic-deadlock") =<< receive
  waitGone eDL2
  putStrLn "deadlock: ok"

  -- 12. CPU-busy sibling + 3 concurrent receivers.
  eBusy <- newEngine defaultEngineParams (childBusyReceivers me)
  threadDelay 5000
  sendEngine eBusy (BS8.pack "aa")
  sendEngine eBusy (BS8.pack "bb")
  sendEngine eBusy (BS8.pack "cc")
  sBusy <- receive
  waitGone eBusy
  putStrLn ("busy-receivers: " ++ BS8.unpack sBusy)

  -- 13. 8-engine / 400-message concurrent fan-out/fan-in stress.
  wEids <- forM [1 .. 8 :: Int] $ \i ->
    newEngine defaultEngineParams { heapSize = 300000, stackSize = 10000 } (childWorker me i)
  forM_ [0 .. 49 :: Int] $ \k ->
    forM_ (zip [1 .. 8 :: Int] wEids) $ \(i, eid) ->
      sendEngine eid (BS8.pack (show i ++ ":" ++ show k))
  replies <- replicateM 8 receive
  forM_ wEids waitGone
  putStrLn ("workers: " ++ unwords (sort (map BS8.unpack replies)))
