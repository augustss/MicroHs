-- A callback is left blocked on an MVar, and then nothing can wake the program any
-- more: the runtime throws BlockedIndefinitelyOnMVar to every blocked thread.  The
-- callback's thread dies of it silently, as a thread of forkIO does: that is not
-- reported as an uncaught exception (emscripten target).
module JSBlockedCallback(main) where
import Control.Concurrent
import Control.Exception
import GHC.Wasm.Prim

foreign import javascript unsafe "setTimeout(() => $1(), $2)" later :: JSVal -> Int -> IO ()

main :: IO ()
main = do
  started <- newEmptyMVar
  never <- newEmptyMVar :: IO (MVar ())
  cb <- syncCallback $ do
    putMVar started ()
    takeMVar never
  later cb 10
  takeMVar started              -- the callback has run, and is left blocked
  freeJSVal cb
  r <- try (takeMVar never)
  case r of
    Left BlockedIndefinitelyOnMVar -> putStrLn "main: BlockedIndefinitelyOnMVar"
    Right () -> putStrLn "takeMVar returned"
