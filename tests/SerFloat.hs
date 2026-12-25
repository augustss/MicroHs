module SerFloat(main) where
import Data.Word
import Data.Double(castWord64ToDouble, castDoubleToWord64)
import Data.Float(castWord32ToFloat, castFloatToWord32)
import System.IO.Serialize

-- Double and Float values must be the same after writeSerialized and readSerialized.

rnd :: Word64 -> Word64
rnd s = s * 6364136223846793005 + 1442695040888963407

doubles :: [Double]
doubles =
  [ 0.1 + 0.2, 1/3, 2/3, 9007199254740993, 1.7976931348623157e308, 2.2250738585072014e-308, 5e-324
  , 0, -0.0, 0.1, 1, 1e22, 1/0, -1/0 ] ++
  filter (\ x -> not (isNaN x)) (map castWord64ToDouble (take 1000 (iterate rnd 42)))

floats :: [Float]
floats =
  [ 0.1, 1/3, 16777215, 3.4028235e38, 1.1754944e-38, 1.0e-45, 0, -0.0, 1/0, -1/0 ] ++
  filter (\ x -> not (isNaN x)) (map (castWord32ToFloat . fromIntegral . (`div` 4294967296)) (take 1000 (iterate rnd 42)))

main :: IO ()
main = do
  mapM_ (\ x -> x `seq` return ()) doubles
  mapM_ (\ x -> x `seq` return ()) floats
  writeSerialized "SerFloat.tmp" (doubles, floats)
  (ds, fs) <- readSerialized "SerFloat.tmp"
  print (take 7 ds)
  print (map castDoubleToWord64 ds == map castDoubleToWord64 doubles)
  print (map castFloatToWord32 fs == map castFloatToWord32 floats)
