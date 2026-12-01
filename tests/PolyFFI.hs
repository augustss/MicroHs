module PolyFFI(main) where

import Foreign.C.String (CString, newCString)
import Foreign.C.Types (CSize)
import Foreign.Ptr (Ptr, castPtr)

-- Explicit forall on a foreign import: noprenex polymorphism must not
-- confuse arity computation or IO detection in code generation.
foreign import ccall "strlen" c_strlen :: forall a . Ptr a -> IO CSize

lenAt :: Ptr b -> IO CSize
lenAt = c_strlen

main :: IO ()
main = do
  cs :: CString <- newCString "hello"
  n1 <- c_strlen cs
  n2 <- lenAt (castPtr cs)
  print n1
  print n2
