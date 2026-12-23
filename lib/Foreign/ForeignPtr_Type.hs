module Foreign.ForeignPtr_Type (
  ForeignPtr,
  FinalizerPtr,
  FinalizerEnvPtr,
) where

import qualified Prelude ()
import Primitives

type FinalizerPtr a = FunPtr (Ptr a -> IO ())
type FinalizerEnvPtr env a = FunPtr (Ptr env -> Ptr a -> IO ())
