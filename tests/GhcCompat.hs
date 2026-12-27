{-# LANGUAGE MagicHash, UnboxedTuples #-}
module GhcCompat(main) where
import GHC.Base(Int(I#), Char(C#), chr#, ord#, (+#))
import GHC.Exts(build)
import GHC.Integer(quotRemInteger, quotInteger, divInteger)
import GHC.Magic(oneShot)
import GHC.ResponseFile(escapeArgs, unescapeArgs)
import GHC.Stack

depth :: HasCallStack => Int
depth = length (getCallStack callStack)

main :: IO ()
main = do
  print depth
  putStrLn (build (\ c n -> c 'o' (c 'k' n)))
  print (unescapeArgs (escapeArgs ["a b", "c'd", "e"]))
  let (# q, r #) = quotRemInteger 17 5
  print (q, r, quotInteger 17 5, divInteger (-17) 5)
  let I# n = 3
  print (C# (chr# (ord# (C# 'a') +# n)), oneShot (+ (1 :: Int)) 41)
