-- A callback that is collected by the JavaScript garbage collector after the program
-- has exited must not be freed in the stopped runtime (emscripten target, node --expose-gc).
module JSFinalizeDead(main) where
import GHC.Wasm.Prim
import System.Exit
import System.Mem(performGC)

-- Report the calls into the runtime that free a callback.
foreign import javascript unsafe "var f = _mhs_js_free_callback; _mhs_js_free_callback = function (sp) { console.log('callback freed' + (mhsjs.dead ? ' in the stopped runtime' : '')); return f(sp); }"
  reportFree :: IO ()
-- Collect garbage from the JavaScript event loop (twice: finalizers run after a collection).
foreign import javascript unsafe "setTimeout(() => { gc(); setTimeout(() => { gc(); setTimeout(() => console.log('collected'), 50) }, 50) }, 10)"
  gcLater :: IO ()

main :: IO ()
main = do
  reportFree
  _ <- syncCallback (pure ())
  performGC                     -- drops the JSVal: only the JavaScript function is left
  gcLater
  putStrLn "main: exit"
  exitWith (ExitFailure 1)      -- the callback is alive: only exit ends the program
