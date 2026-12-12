-- A callback that was left blocked dies of an uncaught exception, deep in a
-- recursion.  Its stack must not be left behind: the next thread to run needs the
-- stack for a recursion of its own (emscripten target; both recursions fit in the
-- default stack one at a time, but not together).
module JSDeepDie(main) where
import Control.Concurrent
import Control.Exception
import GHC.Wasm.Prim

foreign import javascript unsafe "setTimeout(() => $1(), $2)" later :: JSVal -> Int -> IO ()

deep :: Int -> Int
deep 0 = throw (userError "boom at the bottom")
deep n = 1 + deep (n - 1)

deepOk :: Int -> Int
deepOk 0 = 0
deepOk n = 1 + deepOk (n - 1)

main :: IO ()
main = do
  let depth = 60000
  mv <- newEmptyMVar
  cb <- syncCallback $ do
    n <- takeMVar mv
    _ <- evaluate (deep n)
    pure ()
  later cb 10
  threadDelay 50000             -- the callback runs, and is left blocked
  putMVar mv depth
  threadDelay 50000             -- it dies
  putStrLn "main: still running"
  print (deepOk depth)
  freeJSVal cb
