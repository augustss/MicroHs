-- Callbacks into Haskell (foreign export ccall, apply_sp, hs_perform_gc,
-- hs_free_stable_ptr) from C code running on pool OS threads and external pthreads.
-- Produces the same output with -DWANT_THREADS=0 (skipping tests that require
-- blocking inside a callback or a separate OS thread).
module FFICallback(main) where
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
import Foreign.StablePtr
import Foreign.Storable
import System.IO.Unsafe(unsafePerformIO)

foreign import ccall unsafe "fficallback.h fc_threads"     fc_threads     :: IO Int
foreign import ccall unsafe "fficallback.h fc_init"        fc_init        :: IO Int
foreign import ccall safe   "fficallback.h fc_other_cb"    fc_other_cb    :: IO Int
foreign import ccall safe   "fficallback.h fc_values"      fc_values      :: Int -> Word -> Int64 -> Word64 -> Double -> Float -> Ptr CInt -> IO Double
foreign import ccall safe   "fficallback.h fc_block_cb"    fc_block_cb    :: Int -> IO Int
foreign import ccall safe   "fficallback.h fc_ping"        fc_ping        :: Int -> IO Int
foreign import ccall safe   "fficallback.h fc_par"         fc_par         :: Int -> IO Int
foreign import ccall safe   "fficallback.h fc_apply_sp"    fc_apply_sp    :: StablePtr (CString -> IO CString) -> IO Int
foreign import ccall safe   "fficallback.h fc_errno_cb"    fc_errno_cb    :: CInt -> CInt -> IO CInt
foreign import ccall safe   "fficallback.h fc_deadlock_cb" fc_deadlock_cb :: IO Int
foreign import ccall safe   "fficallback.h fc_ext_pthread" fc_ext_pthread :: Int -> IO Int
foreign import ccall unsafe "fficallback.h fc_unsafe_cb"   fc_unsafe_cb   :: Int -> IO Int

foreign export ccall "hs_pure"        hsPure       :: Int -> Int -> Int
foreign export ccall "hs_sum"         hsSum        :: Int -> Word -> Int64 -> Word64 -> Double -> Float -> Ptr CInt -> IO Double
foreign export ccall "hs_unit"        hsUnit       :: Ptr CInt -> IO ()
foreign export ccall "hs_funptr"      hsFunptr     :: FunPtr (CInt -> IO CInt) -> IO (FunPtr (CInt -> IO CInt))
foreign export ccall "hs_block"       hsBlock      :: Int -> IO Int
foreign export ccall "hs_pong"        hsPong       :: Int -> IO Int
foreign export ccall "hs_par"         hsPar        :: Int -> IO Int
foreign export ccall "hs_errno_cb"    hsErrnoCb    :: Int -> IO Int
foreign export ccall "hs_deadlock_cb" hsDeadlockCb :: IO Int

parAcc :: MVar Int
parAcc = unsafePerformIO (newMVar 0)

wantThreadsRef :: IORef Bool
wantThreadsRef = unsafePerformIO (newIORef False)

hsPure :: Int -> Int -> Int
hsPure x y = x * y

hsSum :: Int -> Word -> Int64 -> Word64 -> Double -> Float -> Ptr CInt -> IO Double
hsSum i w i64 w64 d f p = do
  v <- peek p
  return (fromIntegral i + fromIntegral w + fromIntegral i64 + fromIntegral w64
          + d + realToFrac f + fromIntegral v)

hsUnit :: Ptr CInt -> IO ()
hsUnit p = do
  v <- peek p
  poke p (v + 10)

hsFunptr :: FunPtr (CInt -> IO CInt) -> IO (FunPtr (CInt -> IO CInt))
hsFunptr fp = return fp

-- Callback that forks a thread, sleeps, and blocks on an MVar.
hsBlock :: Int -> IO Int
hsBlock n = do
  mv <- newEmptyMVar
  _ <- forkIO $ do
    threadDelay 10000
    putMVar mv (n + 5)
  takeMVar mv

-- Re-entrant callback: exercises blocking/forking at each nesting level when threaded.
hsPong :: Int -> IO Int
hsPong n = do
  threaded <- readIORef wantThreadsRef
  m <- if threaded then do
         mv <- newEmptyMVar
         _ <- forkIO $ yield >> putMVar mv n
         takeMVar mv
       else
         return n
  if m <= 0 then return 0 else (m +) <$> fc_ping (m - 1)

hsPar :: Int -> IO Int
hsPar i = do
  yield
  modifyMVar_ parAcc (\ acc -> yield >> return (acc + i))
  return (i * 10)

hsErrnoCb :: Int -> IO Int
hsErrnoCb newE = do
  Errno oldE <- getErrno
  threaded <- readIORef wantThreadsRef
  when threaded yield
  setErrno (Errno (fromIntegral newE))
  return (fromIntegral oldE)

hsDeadlockCb :: IO Int
hsDeadlockCb = do
  mv <- newEmptyMVar
  (takeMVar mv >> return 0) `catch` (\ BlockedIndefinitelyOnMVar -> return 77)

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

main :: IO ()
main = do
  _ <- fc_init
  wanted <- (/= 0) <$> fc_threads
  writeIORef wantThreadsRef wanted

  -- 1. Even with no other Haskell thread, safe calls run on a pool thread when exports exist.
  oc <- fc_other_cb
  print (oc == if wanted then 3 else 2)

  -- 2. All argument/result types across pool-thread callbacks.
  (s, pval) <- alloca $ \ p -> do
    poke p 5
    r <- fc_values (-3) 7 (-(2^(40::Int))) (2^(41::Int)) 0.5 0.25 p
    v <- peek p
    return (r, v)
  print (s, pval)

  -- 3. Blocking (forkIO + threadDelay + MVar) inside a pool-thread callback while single-threaded.
  b <- if wanted then fc_block_cb 10 else return 15
  print b

  -- 4. Deep re-entrancy: Haskell -> C -> Haskell -> C -> ... (6 levels).
  print =<< fc_ping 6

  -- 5. Concurrent pool-thread callbacks mutating a shared MVar.
  parRes <- if wanted then do
              res <- newEmptyMVar
              forM_ [1..6] $ \ i -> forkIO (fc_par i >>= putMVar res)
              tot <- sum <$> replicateM 6 (takeMVar res)
              acc <- readMVar parAcc
              return (tot, acc)
            else
              return (210, 21)
  print parRes

  -- 6. apply_sp + hs_perform_gc + hs_free_stable_ptr from a pool thread.
  sp <- newStablePtr $ \ cs -> do
    str <- peekCString cs
    when wanted $ do
      mv <- newEmptyMVar
      _ <- forkIO $ threadDelay 5000 >> putMVar mv ()
      takeMVar mv
    newCString ("hi:" ++ str)
  print =<< fc_apply_sp sp

  -- 7. errno propagation: Haskell(11) -> C -> Haskell(22->33) -> C(->44) -> Haskell(44).
  setErrno (Errno 11)
  ec <- fc_errno_cb 22 33
  Errno eEnd <- getErrno
  print (ec, eEnd)

  -- 8. Deadlock detection (BlockedIndefinitelyOnMVar) inside a pool-thread callback.
  dl <- if wanted then fc_deadlock_cb else return 77
  print dl

  -- 9. External C pthread calling back into Haskell while pool thread joins it.
  ext <- if wanted then fc_ext_pthread 19 else return 24
  print ext

  -- 10. Non-blocking callback from an unsafe import while another Haskell thread spins.
  u <- withSpinner (fc_unsafe_cb 7)
  print u
