-- An example of a JIT written in Haskell, see registerJit in Mhs.Extract.
-- It is not part of the test suite, since it needs a runtime compiled with
-- WANT_SAMPLE, e.g.,
--   bin/mhs -ilib -otests/JitNfib.c tests/JitNfib.hs
--   cc -O2 -DWANT_SAMPLE=1 -Isrc/runtime -Isrc/runtime/unix \
--      src/runtime/main.c src/runtime/eval.c tests/JitNfib.c -lm -o JitNfib
--   ./JitNfib
-- The JIT is called on each node that gets hot.  It extracts the code of
-- the function the node belongs to, which can be another node, since every
-- node on the cycle of nfib is a rotation of it, see extractFunction.  It
-- ignores the code if it is small, e.g., the (< 2) in nfib.  For the first
-- one that is not small, which is nfib, it prints the code and exits.
module JitNfib(main) where
import Mhs.Extract
import qualified Mhs.IntMap as M
import Mhs.Reflect(decompile, ppProg)
import Mhs.JIT
import Mhs.Text.PrettyPrint.HughesPJLiteClass(prettyShow)
import Foreign.Ptr(Ptr)
import System.Exit
import System.IO

nfib :: Int -> Int
nfib n = if n < 2 then 1 else nfib (n - 1) + nfib (n - 2) + 1

-- Code with fewer copied nodes is too small to be worth compiling.
minSize :: Int
minSize = 10

-- The number of copied nodes, i.e., the size of the code.
size :: Extraction -> Int
size (Extraction es) = length [ () | (_, e) <- M.toList es, entryWhy e == Copy ]

jit :: Ptr Cell -> IO ()
jit p = do
  mx <- extractFunction defaultLimit p
  case mx of
    Just (f, x) | size x >= minSize -> do
      let progrefs@(prog, refs) = extractionProg x
      putStrLn ("hot node " ++ show p ++ ", function " ++ show f)
{-
      putStrLn (extractionSummary x)
      putStrLn (ppProg (decompile prog))
      putStrLn (unwords ("free:" : map fst refs))
-}
      let cprog = genProg progrefs
      putStrLn $ prettyShow cprog
      error "jit"
    _ -> return ()              -- not a function, or too small

main :: IO ()
main = do
  registerJit jit
  print (nfib 30)
