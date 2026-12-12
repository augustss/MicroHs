-- A callback that returns a value is called from an unsafe import, again and again,
-- while another thread is runnable.  Taking the result of the callback must not
-- reschedule, whatever is left of the calling thread's time slice (emscripten target).
module JSSlice(main) where
import Control.Concurrent
import Control.Monad
import Data.IORef
import GHC.Wasm.Prim

foreign import javascript unsafe "$1()" call0 :: JSVal -> IO JSVal
foreign import javascript unsafe "$1" intToJSVal :: Int -> IO JSVal
foreign import javascript unsafe "$1" jsValToInt :: JSVal -> IO Int

main :: IO ()
main = do
  one <- intToJSVal 1
  cb <- syncCallback' (pure one)
  _ <- forkIO $ forever yield           -- always runnable
  ref <- newIORef (0 :: Int)
  -- The work between the calls varies, so that some call comes when exactly one reduction
  -- is left of the time slice (which depends on the code the compiler generates: if that
  -- changes, the test may no longer hit it).
  forM_ [1 .. 400000 :: Int] $ \ i -> do
    r <- call0 cb >>= jsValToInt
    modifyIORef' ref (+ (r + length (replicate (i `mod` 7 + i `mod` 13) ())))
    when (i `mod` 3 == 0) $ modifyIORef' ref (subtract 0)
  readIORef ref >>= print
  freeJSVal cb
