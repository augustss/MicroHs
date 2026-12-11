-- A callback keeps the program alive after main has finished.  When the last
-- callback is freed the program ends, as it does when main finishes without
-- callbacks: the thread still in threadDelay must not run (emscripten target).
module JSExitCallback(main) where
import Control.Concurrent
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
  _ <- forkIO $ threadDelay 500000 >> putStrLn "ERROR: a thread ran after the program had ended"
  later cb 50
  putStrLn "main: done"
