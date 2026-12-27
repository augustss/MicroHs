module GhcCompat(main) where
import GHC.Exts(build)
import GHC.ResponseFile(escapeArgs, unescapeArgs)
import GHC.Stack

depth :: HasCallStack => Int
depth = length (getCallStack callStack)

main :: IO ()
main = do
  print depth
  putStrLn (build (\ c n -> c 'o' (c 'k' n)))
  print (unescapeArgs (escapeArgs ["a b", "c'd", "e"]))
