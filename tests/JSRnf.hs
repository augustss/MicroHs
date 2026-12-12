-- rnf() in the runtime keeps a bitmap of the nodes it has visited.  A thread inside
-- rnf() calls JavaScript, which calls a callback that dies of an exception: that must
-- not free the bitmap of the calling thread, which goes on using it (emscripten
-- target, built with -fsanitize=address, which reports the use after free).
module JSRnf(main) where
import Control.Exception
import GHC.Wasm.Prim
import Primitives(primRnfErr)
import System.IO.Unsafe

-- Call the callback, and ignore the error it throws.
foreign import javascript unsafe "try { $1() } catch (e) {}" callSwallow :: JSVal -> IO ()

main :: IO ()
main = do
  cb <- syncCallback (throwIO (userError "boom"))
  let xs = [1, unsafePerformIO (callSwallow cb >> pure 2)] ++ [3 .. 1000 :: Int]
  primRnfErr xs `seq` putStrLn "rnf done"
  print (sum xs)
  freeJSVal cb
