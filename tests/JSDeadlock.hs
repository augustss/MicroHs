-- A freed callback does not keep the program alive: a deadlock is still detected
-- (emscripten target).  As in the native runtime, the blocked thread then gets
-- BlockedIndefinitelyOnMVar; if the callback kept the program alive, it never would.
module JSDeadlock(main) where
import Control.Concurrent.MVar
import Control.Exception
import GHC.Wasm.Prim

main :: IO ()
main = do
  cb <- syncCallback (pure ())
  freeJSVal cb
  putStrLn "before the deadlock"
  m <- newEmptyMVar :: IO (MVar ())
  r <- try (takeMVar m)
  case r of
    Left BlockedIndefinitelyOnMVar -> putStrLn "deadlock: BlockedIndefinitelyOnMVar"
    Right () -> putStrLn "takeMVar returned"
