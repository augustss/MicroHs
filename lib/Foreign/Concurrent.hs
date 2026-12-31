-- Copyright 2026 Lennart Augustsson
-- See LICENSE file for full license.
module Foreign.Concurrent(
  newForeignPtr,
  addForeignPtrFinalizer,
  ) where
import qualified Prelude(); import MiniPrelude
import Foreign.ForeignPtr(ForeignPtr, newForeignPtr_)
import Foreign.Ptr(Ptr)
import System.Mem.Weak(addFinalizer)

newForeignPtr :: Ptr a -> IO () -> IO (ForeignPtr a)
newForeignPtr p fin = do
  fp <- newForeignPtr_ p
  addForeignPtrFinalizer fp fin
  return fp

addForeignPtrFinalizer :: ForeignPtr a -> IO () -> IO ()
addForeignPtrFinalizer fp fin = seq fp (addFinalizer fp fin)
