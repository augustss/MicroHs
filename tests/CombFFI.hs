-- The #####FFI section of a .combffi file lists every foreign import of the
-- program, also the ones the compiler wraps: a pure import (in performIO), and
-- an asynchronous JavaScript import (which waits for its Promise).
-- An import of a C function that is not marked unsafe is an ImpThread.
module CombFFI(main) where
import GHC.Wasm.Prim

foreign import ccall unsafe "labs" c_labs :: Int -> IO Int
foreign import ccall "abs" c_absPure :: Int -> Int
foreign import javascript unsafe "$1 + 1" jsPure :: Int -> Int
foreign import javascript unsafe "$1 + 1" jsSync :: Int -> IO Int
foreign import javascript "$1 + 1" jsAsync :: Int -> IO Int
foreign import javascript safe "$1" jsAsyncVal :: JSVal -> IO JSVal

main :: IO ()
main = do
  c_labs (c_absPure 1) >>= print
  jsSync (jsPure 1) >>= jsAsync >>= print
  _ <- jsAsyncVal jsNull
  pure ()
