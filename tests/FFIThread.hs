-- Foreign imports that are not marked unsafe.  The runtime can make such a
-- call on another OS thread (WANT_THREADS), and then the other Haskell threads
-- run while the C function does.
-- The output is the same without WANT_THREADS: the parts where Haskell has to
-- run during a C call are left out when the calls are not made on other OS
-- threads, since they would never finish.
module FFIThread(main) where
import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.IORef
import Data.Int
import Data.Word
import Foreign.C.Error
import Foreign.C.String
import Foreign.C.Types
import Foreign.Marshal.Alloc
import Foreign.Ptr
import Foreign.Storable

-- Does the runtime have WANT_THREADS?
foreign import ccall unsafe "ffithread.h ft_threads" ft_threads :: IO Int
foreign import ccall unsafe "ffithread.h ft_init"    ft_init    :: IO Int
-- Is the call made on another OS thread than the one that called ft_init?
foreign import ccall safe   "ffithread.h ft_other"   ft_other   :: IO Int
-- An import without a safety annotation is safe.
foreign import ccall        "ffithread.h ft_other"   ft_other_d :: IO Int
foreign import ccall unsafe "ffithread.h ft_other"   ft_other_u :: IO Int
-- ft_wait blocks until some thread calls ft_release.
foreign import ccall safe   "ffithread.h ft_wait"    ft_wait    :: Int -> IO Int
foreign import ccall safe   "ffithread.h ft_wait"    ft_wait_pure :: Int -> Int
foreign import ccall unsafe "ffithread.h ft_release" ft_release :: Int -> IO ()
-- The number of threads that are in ft_wait.
foreign import ccall unsafe "ffithread.h ft_inside"  ft_inside  :: IO Int
-- Sleeps for a while in C, and then does ft_release.
foreign import ccall safe   "ffithread.h ft_release_later" ft_release_later :: Int -> IO ()

-- Arguments and results of every kind.
foreign import ccall safe   "ffithread.h ft_sum"   sumS   :: Int -> Word -> Int64 -> Word64 -> Double -> Float -> IO Double
foreign import ccall unsafe "ffithread.h ft_sum"   sumU   :: Int -> Word -> Int64 -> Word64 -> Double -> Float -> IO Double
foreign import ccall safe   "ffithread.h ft_half"  halfS  :: Float -> IO Float
foreign import ccall interruptible "ffithread.h ft_next" nextS :: Ptr a -> IO (Ptr a)
foreign import ccall safe   "ffithread.h ft_store" storeS :: Ptr CInt -> CInt -> IO ()
foreign import ccall safe   "ffithread.h ft_fail"  failS  :: CInt -> IO CInt
foreign import ccall safe   "ffithread.h ft_errno" errnoS :: CInt -> IO CInt
foreign import ccall safe   "ffithread.h ft_twice" twiceS :: Int -> Int
foreign import ccall        "ffithread.h &ft_twice" p_twice :: FunPtr (CInt -> IO CInt)
foreign import ccall safe   "ffithread.h ft_apply" applyS :: FunPtr (CInt -> IO CInt) -> CInt -> IO CInt
foreign import ccall safe   "ffithread.h ft_pick"  pickS  :: CInt -> IO (FunPtr (CInt -> IO CInt))
foreign import ccall safe   "dynamic"              dynS   :: FunPtr (CInt -> IO CInt) -> CInt -> IO CInt
-- Standard C function that is also in the runtime: still gets a threaded wrapper
-- and an address wrapper when compiled.
foreign import ccall safe   "strlen"                 strlenS    :: CString -> IO CSize
foreign import ccall        "string.h &strlen"       p_strlen   :: FunPtr (CString -> IO CSize)
foreign import ccall safe   "dynamic"                dynStrlen  :: FunPtr (CString -> IO CSize) -> CString -> IO CSize
-- Runtime-internal function without a header: falls back to the runtime's own function.
foreign import ccall safe   "iswindows"              iswinS     :: IO Int

-- The argument keeps the pure calls from being shared between two runs.
values :: Int -> IO [String]
values k = do
  s1 <- sumS (-5) 7 (-(2^(40::Int))) (2^(41::Int)) 0.5 0.25
  s2 <- sumU (-5) 7 (-(2^(40::Int))) (2^(41::Int)) 0.5 0.25
  h  <- halfS 5
  p  <- nextS (nullPtr `plusPtr` 41)
  st <- alloca $ \ q -> do poke q 0; storeS q 99; peek q
  r  <- failS 7
  Errno e <- getErrno
  a  <- applyS p_twice 21
  f1 <- pickS 1
  f0 <- pickS 0
  d  <- dynS f1 5
  n  <- withCString "hello" strlenS
  n2 <- withCString "hello!" (dynStrlen p_strlen)
  w  <- iswinS
  let tw = map twiceS [k, k + 1, k + 2]
  _ <- evaluate (sum tw)        -- make the calls now
  return [ show (s1, s2), show h, show (p `minusPtr` nullPtr), show st, show (r, e)
         , show tw, show a, show (f1 == p_twice, f0 == nullFunPtr), show d, show (n, n2, w >= 0) ]

-- Each Haskell thread has its own errno.  A call starts with the errno of its
-- thread, and what it leaves is that thread's, whichever OS thread makes the call.
errnos :: IO ([CInt], [CInt])
errnos = do
  res <- newEmptyMVar
  let calls e = do
        setErrno (Errno e)
        a <- errnoS (e + 1)
        yield
        b <- errnoS (e + 2)
        Errno c <- getErrno
        return [a, b, c]
  _ <- forkIO $ calls 11 >>= putMVar res
  xs <- calls 5
  ys <- takeMVar res
  return (xs, ys)

-- Run the action while another thread is runnable.
withSpinner :: IO a -> IO a
withSpinner io = do
  stop <- newIORef False
  done <- newEmptyMVar
  let spin = do
        s <- readIORef stop
        if s then putMVar done () else yield >> spin
  _ <- forkIO spin
  r <- io
  writeIORef stop True
  takeMVar done
  return r

-- Wait until n threads are in ft_wait.
inside :: Int -> IO ()
inside n = do
  k <- ft_inside
  when (k /= n) $ yield >> inside n

-- A thread waits in C, until a thread that has slept lets it through.
gate :: IO Int
gate = do
  res <- newEmptyMVar
  _ <- forkIO $ ft_wait 40 >>= putMVar res
  _ <- forkIO $ threadDelay 20000 >> ft_release 2
  takeMVar res

-- Every Haskell thread waits: two of them in C, where one lets the other through.
asleep :: IO Int
asleep = do
  res <- newEmptyMVar
  _ <- forkIO $ ft_wait 50 >>= putMVar res
  _ <- forkIO $ ft_release_later 3
  takeMVar res

-- Many threads are in C at the same time.
many :: Int -> IO Int
many n = do
  res <- newEmptyMVar
  forM_ [1 .. n] $ \ i -> forkIO $ ft_wait i >>= putMVar res
  inside n
  replicateM_ n (ft_release 1)
  sum <$> replicateM n (takeMVar res)

-- Start killThread for a thread that is in ft_wait; killed is filled when it returns.
killInside :: ThreadId -> IO (MVar ())
killInside t = do
  inside 1
  killed <- newEmptyMVar
  _ <- forkIO $ killThread t >> putMVar killed ()
  yield                         -- killThread runs, and waits
  return killed

-- A thread in a foreign call is not killed until the call returns.
kill :: IO (Bool, String)
kill = do
  fin <- newEmptyMVar
  t <- forkIO $ void (ft_wait 0) `finally` putMVar fin "finally"
  killed <- killInside t
  waiting <- isEmptyMVar killed -- killThread has not returned
  ft_release 0
  takeMVar killed
  s <- takeMVar fin
  return (waiting, s)

-- The exception drops the result of the call.  The handler makes the same call
-- again, which is a new call and not the old one with its result.
again :: IO Int
again = do
  res <- newEmptyMVar
  let handler :: AsyncException -> IO Int
      handler _ = ft_wait 7
  t <- forkIO $ (ft_wait 7 `catch` handler) >>= putMVar res
  killed <- killInside t
  ft_release 1                  -- the call returns 8, and the exception is raised
  takeMVar killed
  ft_release 2                  -- for the call of the handler
  takeMVar res

-- A shared pure safe call whose redex is updated by another thread while we wait:
-- our unconsumed result must be dropped on a synchronous exception (useExn = True)
-- or yield (useExn = False) so a later call with the same arguments makes a fresh call.
staleDrop :: Bool -> Int -> IO Int
staleDrop useExn k = do
  let shared = ft_wait_pure k
  first <- newIORef True
  winnerDone <- newEmptyMVar
  d1 <- newEmptyMVar
  d2 <- newEmptyMVar
  let handler :: ErrorCall -> IO Int
      handler _ = ft_wait k
      run done = do
        r <- (do v <- evaluate shared
                 isFirst <- readIORef first
                 if isFirst then do
                   writeIORef first False
                   putMVar winnerDone ()
                   return v
                 else if useExn then
                   error "boom"
                 else do
                   yield
                   ft_wait k) `catch` handler
        putMVar done r
  _ <- forkIO (run d1)
  _ <- forkIO (run d2)
  inside 2
  ft_release 1                  -- winner gets k + 1, updates shared, sets first := False
  takeMVar winnerDone
  ft_release 2                  -- loser gets k + 2 (stale!), sees shared == k + 1, drops k + 2
  inside 1                      -- loser must be blocked in a fresh ft_wait k
  ft_release 3                  -- wakes loser's fresh call with k + 3
  r1 <- takeMVar d1
  r2 <- takeMVar d2
  return (r1 + r2)

main :: IO ()
main = do
  _ <- ft_init
  -- No other thread can run, so the calls are made on this OS thread.
  vs1 <- values 1
  mapM_ putStrLn vs1
  -- With another thread runnable they are made on other OS threads.
  vs2 <- withSpinner (values 1)
  print (vs1 == vs2)
  -- The calls are made on other OS threads exactly when the runtime has them.
  wanted <- (/= 0) <$> ft_threads
  alone <- (/= 0) <$> ft_other
  threads <- (/= 0) <$> withSpinner ft_other
  print (not alone, threads == wanted)
  -- So is an import without a safety annotation, and never one marked unsafe.
  dflt <- (/= 0) <$> withSpinner ft_other_d
  unsafe <- (/= 0) <$> withSpinner ft_other_u
  print (dflt == wanted, not unsafe)
  errnos >>= print
  -- A C function that blocks until Haskell lets it go on.
  let blocking :: Show a => a -> IO a -> IO ()
      blocking expected io = (if threads then io else return expected) >>= print
  blocking 42 gate
  blocking 53 asleep
  blocking 90 (many 12)
  blocking 27 (many 6)
  blocking (True, "finally") kill
  blocking 9 again
  blocking 18 (staleDrop True 7)
  blocking 20 (staleDrop False 8)
