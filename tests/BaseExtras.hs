module BaseExtras where
import Control.Concurrent
import Data.IORef
import Foreign.Concurrent (addForeignPtrFinalizer, newForeignPtr)
import Foreign.Marshal.Alloc (free, mallocBytes)
import Foreign.Marshal.Array (peekArray)
import Foreign.Marshal.Pool
import Foreign.Storable (peek, pokeElemOff)
import System.Environment.Blank
import System.Mem (performGC)
import Text.Show.Functions ()

main :: IO ()
main = do
  -- 1. Text.Show.Functions
  print ((+ (1 :: Int)) :: Int -> Int)

  -- 2. System.Environment.Blank
  let var = "MHS_TEST_BLANK_VAR"
  unsetEnv var
  print =<< getEnv var
  print =<< getEnvDefault var "fallback"
  setEnv var "" True
  print =<< getEnv var
  setEnv var "first" False
  print =<< getEnv var
  setEnv var "second" True
  print =<< getEnv var
  unsetEnv var
  print =<< getEnv var

  -- 3. Foreign.Marshal.Pool
  res <- withPool $ \ pool -> do
    p1 <- pooledNew pool (42 :: Int)
    v1 <- peek p1
    p2 <- pooledNewArray pool [10, 20, 30 :: Int]
    p2' <- pooledReallocArray pool p2 4
    pokeElemOff p2' 3 (40 :: Int)
    xs <- peekArray 4 p2'
    p3 <- pooledNewArray0 pool (0 :: Int) [1, 2]
    xs0 <- peekArray 3 p3
    return (v1, xs, xs0)
  print res

  -- 4. Foreign.Concurrent
  done <- newEmptyMVar
  logRef <- newIORef ([] :: [String])
  do
    p <- mallocBytes 8
    fp <- newForeignPtr p $ do
      free p
      modifyIORef' logRef ("fin1" :)
    addForeignPtrFinalizer fp $ do
      modifyIORef' logRef ("fin2" :)
      putMVar done ()
  performGC
  takeMVar done
  threadDelay 10000
  readIORef logRef >>= print . length
