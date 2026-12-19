module RecUpdType(main) where
import Control.Exception

-- A record update may change a type parameter; constructors without the
-- updated field fail at run time (Haskell 2010).
data R a = R1 { val :: a, tag :: Int }
         | R2 { tag :: Int }
         | R3

main :: IO ()
main = do
  let r = R1 { val = 'x', tag = 1 }
      r' = r { val = True }
  case r' of
    R1 b t -> print (b, t)
    _      -> putStrLn "other"
  print (tag (R2 { tag = 7 }) )
  -- R3 has no 'val' field, so the update fails at run time.
  e <- try (evaluate (case (R3 :: R Char) { val = True } of { R3 -> 0; _ -> 1 :: Int }))
  putStrLn (either (\(ErrorCall _) -> "recUpdError") show e)
