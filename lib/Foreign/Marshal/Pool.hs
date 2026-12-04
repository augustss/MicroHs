-- Copyright 2026 Lennart Augustsson
-- See LICENSE file for full license.
module Foreign.Marshal.Pool(
  Pool,
  newPool,
  freePool,
  withPool,
  pooledMalloc,
  pooledMallocBytes,
  pooledRealloc,
  pooledReallocBytes,
  pooledMallocArray,
  pooledMallocArray0,
  pooledReallocArray,
  pooledReallocArray0,
  pooledNew,
  pooledNewArray,
  pooledNewArray0,
  ) where
import qualified Prelude(); import MiniPrelude
import Control.Error(undefined)
import Control.Exception(bracket)
import Data.IORef
import Foreign.Marshal.Alloc(free, mallocBytes, reallocBytes)
import Foreign.Marshal.Array(pokeArray, pokeArray0)
import Foreign.Ptr(Ptr, castPtr, nullPtr)
import Foreign.Storable(Storable(..))

newtype Pool = Pool (IORef [Ptr ()])

newPool :: IO Pool
newPool = Pool <$> newIORef []

freePool :: Pool -> IO ()
freePool (Pool ref) = do
  ps <- readIORef ref
  writeIORef ref []
  mapM_ free ps

withPool :: (Pool -> IO b) -> IO b
withPool = bracket newPool freePool

pooledMallocBytes :: Pool -> Int -> IO (Ptr a)
pooledMallocBytes (Pool ref) size = do
  p <- mallocBytes size
  modifyIORef' ref (castPtr p :)
  return p

pooledMalloc :: forall a . Storable a => Pool -> IO (Ptr a)
pooledMalloc pool = pooledMallocBytes pool (sizeOf (undefined :: a))

pooledReallocBytes :: Pool -> Ptr a -> Int -> IO (Ptr a)
pooledReallocBytes pool ptr size
  | ptr == nullPtr = pooledMallocBytes pool size
  | otherwise = do
      let Pool ref = pool
      q <- reallocBytes ptr size
      when (q /= nullPtr) $
        modifyIORef' ref (replacePtr (castPtr ptr) (castPtr q))
      return q
  where
    replacePtr _ _ [] = []
    replacePtr old new (x:xs)
      | x == old  = new : xs
      | otherwise = x : replacePtr old new xs

pooledRealloc :: forall a . Storable a => Pool -> Ptr a -> IO (Ptr a)
pooledRealloc pool ptr = pooledReallocBytes pool ptr (sizeOf (undefined :: a))

pooledMallocArray :: forall a . Storable a => Pool -> Int -> IO (Ptr a)
pooledMallocArray pool size = pooledMallocBytes pool (size * sizeOf (undefined :: a))

pooledMallocArray0 :: forall a . Storable a => Pool -> Int -> IO (Ptr a)
pooledMallocArray0 pool size = pooledMallocArray pool (size + 1)

pooledReallocArray :: forall a . Storable a => Pool -> Ptr a -> Int -> IO (Ptr a)
pooledReallocArray pool ptr size = pooledReallocBytes pool ptr (size * sizeOf (undefined :: a))

pooledReallocArray0 :: forall a . Storable a => Pool -> Ptr a -> Int -> IO (Ptr a)
pooledReallocArray0 pool ptr size = pooledReallocArray pool ptr (size + 1)

pooledNew :: Storable a => Pool -> a -> IO (Ptr a)
pooledNew pool val = do
  p <- pooledMalloc pool
  poke p val
  return p

pooledNewArray :: Storable a => Pool -> [a] -> IO (Ptr a)
pooledNewArray pool vals = do
  p <- pooledMallocArray pool (length vals)
  pokeArray p vals
  return p

pooledNewArray0 :: Storable a => Pool -> a -> [a] -> IO (Ptr a)
pooledNewArray0 pool marker vals = do
  p <- pooledMallocArray0 pool (length vals)
  pokeArray0 marker p vals
  return p
