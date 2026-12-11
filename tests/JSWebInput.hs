-- The emscripten_web target (mhs itself in a web page, see web-mhs/) is built with
-- ASYNCIFY: its input routine sleeps (emscripten_sleep) until JavaScript supplies a
-- character with _set_input_char.  That unwinds the C stack of main, which must
-- therefore not contain a JavaScript frame.
module JSWebInput(main) where
import Control.Monad

foreign import ccall "GETRAW" c_getRaw :: IO Int

main :: IO ()
main = do
  putStrLn "waiting for input"
  cs <- replicateM 2 c_getRaw
  putStrLn $ "got " ++ show cs
