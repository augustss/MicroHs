-- The last callback is freed from the JavaScript event loop while main is blocked:
-- nothing can wake main any more, so it gets BlockedIndefinitelyOnMVar, as it does
-- when the callback is freed before main blocks (JSDeadlock; emscripten target).
module JSDeadlockFree(main) where
import Control.Concurrent.MVar
import Control.Exception
import Data.IORef
import GHC.Wasm.Prim

foreign import javascript unsafe "setTimeout(() => $1(), $2)" later :: JSVal -> Int -> IO ()

main :: IO ()
main = do
  ref <- newIORef jsNull
  cb <- syncCallback $ do
    putStrLn "callback: freeing itself"
    readIORef ref >>= freeJSVal
  writeIORef ref cb
  later cb 10
  putStrLn "before the deadlock"
  m <- newEmptyMVar :: IO (MVar ())
  r <- try (takeMVar m)
  case r of
    Left BlockedIndefinitelyOnMVar -> putStrLn "deadlock: BlockedIndefinitelyOnMVar"
    Right () -> putStrLn "takeMVar returned"
