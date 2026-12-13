-- A callback that was left blocked dies of an uncaught exception, and showing that
-- exception yields.  The runtime reports the exception, and the other threads go on
-- (emscripten target).
module JSShowYield(main) where
import Control.Concurrent
import Control.Exception
import GHC.Wasm.Prim
import System.IO.Unsafe

foreign import javascript unsafe "setTimeout(() => $1(), $2)" later :: JSVal -> Int -> IO ()

data YieldShow = YieldShow
instance Show YieldShow where
  show _ = unsafePerformIO (yield >> pure "YieldShow")
instance Exception YieldShow

main :: IO ()
main = do
  mv <- newEmptyMVar
  cb <- syncCallback $ takeMVar mv >> throwIO YieldShow
  later cb 10
  threadDelay 50000             -- the callback runs, and is left blocked
  putMVar mv ()                 -- now it is runnable, behind main
  yield                         -- it dies while main is runnable too
  putStrLn "main: still running"
  freeJSVal cb
