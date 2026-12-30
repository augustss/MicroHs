module ForeignPtr(main) where
import Data.IORef
import Data.Word
import System.Mem
import Foreign.Ptr
import Foreign.ForeignPtr
import Foreign.ForeignPtr.Unsafe
import Foreign.Concurrent as FC
import Foreign.Marshal.Alloc
import Foreign.Marshal.Utils
import Foreign.C.Types
import Foreign.C.String
import Foreign.Storable

add :: Ptr a -> Int -> Ptr a
add = plusPtr

sInt :: Int
sInt = sizeOf (0::Int)

testStorable :: forall a . (Storable a, Eq a, Show a) => a -> IO Bool
testStorable x = alloca $ \ p -> do
  poke p x
  y <- peek p
  return (x == y && sizeOf x > 0)

main :: IO ()
main = do
  fp <- mallocForeignPtrArray 2
  withForeignPtr fp $ \ p -> do
    poke p (42::Int)
    poke (add p sInt) (88::Int)
  withForeignPtr fp $ \ p -> do
    performGC
    peek p >>= print
    peek (add p sInt) >>= print
  let fp1 :: ForeignPtr Int
      fp1 = plusForeignPtr fp sInt
  withForeignPtr fp1 $ \ p -> do
    peek p >>= print
  performGC

  -- finalizeForeignPtr + addForeignPtrConcFinalizer (LIFO, idempotent, plusForeignPtr)
  logRef <- newIORef ([] :: [String])
  fp2 <- mallocForeignPtrBytes 16
  addForeignPtrConcFinalizer fp2 (modifyIORef' logRef ("first" :))
  addForeignPtrConcFinalizer fp2 (modifyIORef' logRef ("second" :))
  let fp2' = plusForeignPtr fp2 4
  finalizeForeignPtr fp2'
  finalizeForeignPtr fp2
  performGC
  readIORef logRef >>= print . reverse

  -- Foreign.Concurrent.newForeignPtr + finalizeForeignPtr
  cRef <- newIORef (0 :: Int)
  p0 <- mallocBytes 8
  fp3 <- FC.newForeignPtr p0 (modifyIORef' cRef (+ 1) >> free p0)
  finalizeForeignPtr fp3
  finalizeForeignPtr fp3
  performGC
  readIORef cRef >>= print

  -- fillBytes
  allocaBytes 8 $ \ p -> do
    fillBytes p 0xAB 8
    fillBytes (plusPtr p 2) 0x00 3
    fillBytes p 0xFF 0
    bs <- mapM (peekByteOff p :: Int -> IO Word8) [0..7]
    print bs

  -- allocaBytesAligned
  let checkAlign a = allocaBytesAligned 37 a $ \ (p :: Ptr Word8) -> do
        let remA = if a <= 1 then 0 else ptrToWordPtr p `rem` fromIntegral a
        fillBytes p 0x5A 37
        v0 <- peekByteOff p 0 :: IO Word8
        vLast <- peekByteOff p 36 :: IO Word8
        return (remA == 0 && v0 == 0x5A && vLast == 0x5A)
  mapM checkAlign [1, 8, 16, 32, 64, 128, 256] >>= print

  -- Foreign.C.String casts, UTF-8 withCStringLen, CWString
  let chars = ['\0', 'A', '\127', '\128', '\255']
  print (map (castCCharToChar . castCharToCChar) chars == chars)
  print (map (castCUCharToChar . castCharToCUChar) chars == chars)
  print (map (castCSCharToChar . castCharToCSChar) chars == chars)
  -- Verify castCharToCChar matches C char poke/peek signedness
  alloca $ \ (pc :: Ptr CChar) -> do
    poke pc (castCharToCChar '\255')
    v <- peek pc
    print (v == castCharToCChar '\255')
  withCStringLen "a\955" $ \ csl@(_, len) -> do
    s <- peekCStringLen csl
    print (len, s == "a\955")
  charIsRepresentable '\955' >>= print
  withCWString "hi\955" $ \ cws -> do
    s <- peekCWString cws
    print (s == "hi\955")
  withCWStringLen "hi\955" $ \ cwsl@(_, len) -> do
    s <- peekCWStringLen cwsl
    print (len, s == "hi\955")

  -- New Storable instances
  r1 <- testStorable (CWchar 955)
  r2 <- testStorable (CUSeconds 123456)
  r3 <- testStorable (CSUSeconds (-123456))
  r4 <- testStorable (CPtrdiff 42)
  r5 <- testStorable (CSSize (-42))
  r6 <- testStorable (CIntPtr (-99))
  r7 <- testStorable (CUIntPtr 99)
  r8 <- testStorable (CIntMax (-1000000000000))
  r9 <- testStorable (CUIntMax 1000000000000)
  r10 <- testStorable (CSigAtomic 7)
  print [r1, r2, r3, r4, r5, r6, r7, r8, r9, r10]

  -- Partial application of withForeignPtr and shared touchForeignPtr must keep fp alive across GCs
  finRef <- newIORef (0 :: Int)
  fp4 <- mallocForeignPtr
  withForeignPtr fp4 (`poke` (123 :: Int))
  addForeignPtrConcFinalizer fp4 (modifyIORef' finRef (+ 1))
  let use4 = withForeignPtr fp4
      loop4 0 = return True
      loop4 i = do
        v <- use4 peek
        performGC
        f <- readIORef finRef
        if v == 123 && f == 0 then loop4 (i - 1) else return False
  loop4 (20 :: Int) >>= print
  fp5 <- mallocForeignPtr
  let p5 = unsafeForeignPtrToPtr fp5
  poke p5 (456 :: Int)
  finRef5 <- newIORef (0 :: Int)
  addForeignPtrConcFinalizer fp5 (modifyIORef' finRef5 (+ 1))
  let rd5 = peek p5 <* touchForeignPtr fp5
      loop5 0 = return True
      loop5 i = do
        v <- rd5
        performGC
        f <- readIORef finRef5
        if v == 456 && f == 0 then loop5 (i - 1) else return False
  loop5 (20 :: Int) >>= print
