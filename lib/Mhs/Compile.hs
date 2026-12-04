-- Copyright 2026 Lennart Augustsson
-- See LICENSE file for full license.
module Mhs.Compile
  ( compile
  , mkJit
  , jitHelpers
  , JitHelpers(..)
  , getJitHelpers
  ) where
import qualified Prelude(); import MiniPrelude
import Data.Word(Word32)
import Foreign.Ptr(Ptr, nullPtr)
import Foreign.Storable(peekByteOff, sizeOf)
import Primitives(IOArray, AnyType)
import Mhs.Extract(extract)

primMkJit :: forall a . Ptr Word32 -> Int -> Int -> IOArray AnyType -> IO a
primMkJit = _primitive "IO.mkjit"

primJitHelpers :: IO (Ptr ())
primJitHelpers = _primitive "IO.jithelpers"

data JitHelpers = JitHelpers
  { jhEvala         :: Ptr ()
  , jhEvalaTop      :: Ptr ()
  , jhEvalaRet      :: Ptr ()
  , jhEvalaGobool   :: Ptr ()
  , jhEvalaYield    :: Ptr ()
  , jhBumpRefillAsm :: Ptr ()
  } deriving (Show)

jitHelpers :: IO (Ptr ())
jitHelpers = primJitHelpers

getJitHelpers :: IO (Maybe JitHelpers)
getJitHelpers = do
  p <- primJitHelpers
  if p == nullPtr
    then return Nothing
    else do
      let ws = sizeOf p
          at i = peekByteOff p (i * ws)
      Just <$> (JitHelpers <$> at 0 <*> at 1 <*> at 2 <*> at 3 <*> at 4 <*> at 5)

mkJit :: forall a . Ptr Word32 -> Int -> Int -> IOArray AnyType -> IO a
mkJit = primMkJit

-- | Compile a function to native machine code (skeleton).
-- Returns a compiled version of the function, or the value itself if not a function,
-- or errors out if JIT compilation is unavailable or fails.
compile :: forall a . a -> IO a
compile x = do
  mjh <- getJitHelpers
  case mjh of
    Nothing -> error "Mhs.Compile.compile: native JIT is not supported in this runtime"
    Just _jh -> do
      _mext <- extract 10000 x
      return x
