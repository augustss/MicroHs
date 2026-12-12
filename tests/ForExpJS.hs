module ForExpJS where
import Control.Concurrent
import Data.IORef
import GHC.Wasm.Prim

foreign export javascript addOne :: Int -> IO Int
foreign export javascript "isPos" gt0 :: Int -> Bool
foreign export javascript scale :: Double -> Double -> Double
foreign export javascript setup :: IO ()
foreign export javascript forkLater :: IO ()

foreign import javascript unsafe "globalThis.savedCb = $1" saveCb :: JSVal -> IO ()

-- Without a main the exports are the program: it is not over when one of them has
-- finished, nor when the last callback is freed.  The callback wakes a thread, and
-- frees itself; the exports still work after that.
setup :: IO ()
setup = do
  mv <- newEmptyMVar
  _ <- forkIO $ takeMVar mv >> putStrLn "the woken thread ran"
  ref <- newIORef jsNull
  cb <- syncCallback $ do
    putStrLn "callback called"
    putMVar mv ()
    readIORef ref >>= freeJSVal
  writeIORef ref cb
  saveCb cb
  putStrLn "setup done"

addOne :: Int -> IO Int
addOne x = do
  putStrLn "addOne called"
  pure (x + 1)

gt0 :: Int -> Bool
gt0 x = x > 0

scale :: Double -> Double -> Double
scale = (*)

-- A thread forked by an export runs from the JavaScript event loop, after the
-- export has returned, also when no callback exists.
forkLater :: IO ()
forkLater = do
  _ <- forkIO $ putStrLn "the forked thread ran"
  putStrLn "forkLater done"
