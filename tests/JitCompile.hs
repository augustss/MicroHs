module JitCompile(main) where
import Data.Bits
import Data.Word
import Foreign.Marshal.Array
import Foreign.Ptr
import Mhs.Compile
import Primitives(IOArray, AnyType, primArrAlloc)
import System.Mem(performGC)
import Unsafe.Coerce(unsafeCoerce)

movImm64 :: Word8 -> Word64 -> [Word32]
movImm64 reg w =
  [ 0xD2800000 .|. (fromIntegral ((w `shiftR`  0) .&. 0xFFFF) `shiftL` 5) .|. r
  , 0xF2A00000 .|. (fromIntegral ((w `shiftR` 16) .&. 0xFFFF) `shiftL` 5) .|. r
  , 0xF2C00000 .|. (fromIntegral ((w `shiftR` 32) .&. 0xFFFF) `shiftL` 5) .|. r
  , 0xF2E00000 .|. (fromIntegral ((w `shiftR` 48) .&. 0xFFFF) `shiftL` 5) .|. r
  ]
  where r = fromIntegral reg

main :: IO ()
main = do
  mjh <- getJitHelpers
  putStrLn $ "hasJit: " ++ show (case mjh of Just _ -> True; Nothing -> False)
  f <- compile ((+ (1 :: Int)))
  print (f 41)
  v <- compile (42 :: Int)
  print v
  case mjh of
    Nothing -> putStrLn "no helpers"
    Just jh -> do
      let thunk :: Int
          thunk = sum [1 .. 10] + 68  -- 55 + 68 = 123
      refs <- primArrAlloc 1 (unsafeCoerce thunk :: AnyType) :: IO (IOArray AnyType)
      let insns :: [Word32]
          insns =
            [ 0xF9401420  -- ldr x0, [x1, #40] (jd_refs[0])
            ]
            ++ movImm64 2 (fromIntegral (ptrToWordPtr (jhEvalaTop jh)))
            ++ [ 0xD61F0040 ] -- br x2
      jitVal <- withArray insns $ \p ->
        mkJit p (length insns * 4) 0 refs :: IO Int
      performGC
      print jitVal
      performGC
      putStrLn "done"
