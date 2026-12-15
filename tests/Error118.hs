module Error118(main) where
import GHC.Wasm.Prim

-- The Haskell function of a JavaScript callback must be an IO action.
foreign import javascript "wrapper sync" mkCb :: (JSVal -> JSVal) -> IO JSVal

main :: IO ()
main = mkCb id >> pure ()
