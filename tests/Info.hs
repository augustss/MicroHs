module Info(main) where
import Data.Version
import Data.Word
import Foreign.Storable
import Foreign.Marshal.Utils
import Foreign.Ptr
import System.Info as I

foreign import capi "want_gmp"   want_gmp   :: Int
foreign import capi "want_imath" want_imath :: Int
foreign import capi "has_asm"    has_asm    :: Int

main :: IO ()
main = do
  putStrLn $ "Running on " ++ I.os ++ ", " ++ I.arch
  putStrLn $ "Compiler " ++ I.compilerName ++ "-" ++ showVersion I.fullCompilerVersion
  putStr $ show _wordSize ++ " bit words, "

  let
    w :: Word
    w = if _wordSize == 32 then 0x01000002 else 0x0100000000000002
  p <- new w
  b <- peek (castPtr p :: Ptr Word8)
  putStrLn $
    case b of
      1 -> "big endian"
      2 -> "little endian"
      _ -> "mystery endian"

  putStrLn $ "Integer implemented with " ++
    if want_gmp /= 0 then "GMP" else if want_imath /= 0 then "imath" else "Haskell"
  putStrLn $ "Evaluator: " ++
    if has_asm /= 0 then "assembly" else "C"
