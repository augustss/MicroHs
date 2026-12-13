-- The JavaScript code of an unsafe import throws a value that cannot be shown
-- (reading its message throws).  That unwinds the runtime, which must be marked
-- as stopped anyway, so that a callback called later is refused (emscripten
-- target; JSTrap.pre keeps node alive after the exception).
-- Expected: the two lines of JSStopBare.ref, exit status 1.
module JSStopBare(main) where
import GHC.Wasm.Prim

foreign import javascript unsafe "setTimeout(() => { try { $1(); console.log('later: the callback ran') } catch (e) { console.log('later: ' + (String(e.message).indexOf('runtime has stopped') >= 0 ? 'refused' : e.message)) } }, 50)"
  later :: JSVal -> IO ()
foreign import javascript unsafe "throw { get message() { throw new RangeError('no message') } }"
  throwBad :: IO ()

main :: IO ()
main = do
  cb <- syncCallback (putStrLn "callback ran")
  later cb
  throwBad
  putStrLn "not reached"
