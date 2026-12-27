module GCBytes(main) where
import Control.Monad
import qualified Data.ByteString as B
import Data.Bits
import Data.IORef
import Foreign.ForeignPtr
import Mhs.MutArr
import System.Directory
import System.IO
import System.Mem.Weak

-- The memory of a ByteString, an array, a buffer from mallocForeignPtrBytes,
-- and the digits of an Integer is not in the cell heap.
-- Allocating a lot of it must make the garbage collector run, even when
-- few cells are allocated.  Each test allocates 64 MB, a megabyte at a
-- time, and keeps none of it.  testgcbytes runs this with a heap of
-- 16 MB.  A weak pointer made before the loop tells if there was a
-- collection.
test :: String -> (Int -> IO Int) -> IO ()
test name alloc = do
  key <- newIORef ()
  w <- mkWeakPtr key Nothing
  r <- newIORef 0
  forM_ [1 .. 64 :: Int] $ \ i -> do
    n <- alloc i
    modifyIORef' r (+ n)
  s <- readIORef r
  m <- deRefWeak w
  putStrLn $ name ++ " " ++ show s ++ maybe ": collected" (const ": not collected") m

mega :: Int
mega = 1048576

main :: IO ()
main = do
  test "replicate" $ \ i -> return $! B.length (B.replicate mega (fromIntegral i))
  let tmp = "GCBytes.tmp"
  B.writeFile tmp (B.replicate mega 0)
  test "hGet" $ \ _ -> do
    h <- openBinaryFile tmp ReadMode
    b <- B.hGet h mega
    hClose h
    return (B.length b)
  removeFile tmp
  test "array" $ \ i -> do
    a <- newMutIOArr (mega `div` 8) i
    (8 *) <$> sizeMutIOArr a
  test "buffer" $ \ _ -> do
    p <- mallocForeignPtrBytes mega
    touchForeignPtr p
    return mega
  test "Integer" $ \ i -> do
    let n = shiftL (toInteger i) (8 * mega)
    return $! if testBit n (8 * mega + 7) then 0 else mega
