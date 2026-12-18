module TestSharing(main) where
import System.IO.Unsafe(unsafePerformIO)

-- The let-bound 'a' is referenced only under the lambda 'g', which is
-- called five times.  Substituting 'a' under the lambda would re-run
-- its printing action on every call; preserving sharing prints ARR once.
f :: Int -> Int
f n =
  let a = unsafePerformIO (putStrLn "ARR" >> return (3 * n))
      g = \() -> a
  in sum [ g(), g(), g(), g(), g() ]

main :: IO ()
main = print (f 5)
