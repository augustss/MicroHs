module GCBytes(main) where
import Control.Monad
import qualified Data.ByteString as B
import Data.Bits
import Data.IORef
import Foreign.ForeignPtr
import Foreign.Marshal.Alloc
import Foreign.Storable
import Mhs.MutArr
import System.Directory
import System.IO
import System.Mem
import System.Mem.Weak

-- Memory allocated outside the cell heap (bytestrings, arrays, ForeignPtr
-- buffers, Integer digits) is tracked centrally in malloc/realloc/free.
-- Each allocating test allocates 64 MB in 1 MB pieces under a 16 MB heap
-- (-H1M) and checks via a weak pointer whether GC ran.
-- allocaBytes and shrinkMutIOArr release their memory back (via free / realloc),
-- so their net allocation stays small and does not trigger a spurious GC.
test :: String -> (Int -> IO Int) -> IO ()
test name alloc = do
  performGC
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
  test "alloca" $ \ i ->
    allocaBytes mega $ \ p -> do
      pokeByteOff p 0 (fromIntegral i :: Int)
      v <- peekByteOff p 0 :: IO Int
      return $! if v == i then mega else 0
  -- Verify shrinkMutIOArr reallocs (releasing memory) and keeps shared refs valid.
  kept <- newIORef ([] :: [MutIOArr Int])
  test "shrink" $ \ i -> do
    a <- newMutIOArr (mega `div` 8) i
    let shared = a
    shrinkMutIOArr a 10
    sz <- sizeMutIOArr shared
    v <- unsafeReadMutIOArr shared 9
    shrinkMutIOArr a 0
    sz0 <- sizeMutIOArr shared
    modifyIORef' kept (shared :)
    return $! if sz == 10 && v == i && sz0 == 0 then mega else 0
  ks <- readIORef kept
  print (length ks)
