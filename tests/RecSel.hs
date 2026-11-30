module RecSel(main) where
import Control.Exception

-- Field selection.  A case on a type with one constructor that returns one
-- of the fields uses the F_n_j combinator, e.g., record field selectors,
-- fst, snd, and the selections of a lazy pattern binding.

data R = R { f1, f2, f3, f4, f5, f6, f7, f8 :: Int }
data S = S { s1 :: !Int, s2 :: Int }
data M = MA { m1 :: Int, m2 :: Int } | MB { m2 :: Int }      -- not used for two constructors
data P a = P { p1 :: a, p2 :: Int }

r0 :: R
r0 = R 1 2 3 4 5 6 7 8

-- Mutually recursive local definitions are selected from a tuple.
evenOdd :: Int -> (Bool, Bool)
evenOdd n = (ev n, od n)
  where ev 0 = True
        ev k = od (k - 1)
        od 0 = False
        od k = ev (k - 1)

-- Lazy pattern bindings.
divMod' :: Int -> Int -> Int
divMod' x y = let (q, r) = x `divMod` y in q * 100 + r

-- Many selections, which do not allocate.
total :: Int -> Int -> R -> Int
total 0 acc _ = acc
total n acc r = let acc' = acc + f1 r + f8 r in acc' `seq` total (n - 1) acc' r

-- The combinator used directly, so the runtime is tested whatever the compiler generates.
data T = T Int String Bool
selT0 :: T -> Int
selT0 = _primitive "F_3_0"
selT1 :: T -> String
selT1 = _primitive "F_3_1"
selT2 :: T -> Bool
selT2 = _primitive "F_3_2"

main :: IO ()
main = do
  print (f1 r0, f2 r0, f5 r0, f8 r0)
  print (total 100000 0 r0)
  print (s1 (S 1 2), s2 (S 1 2))
  print (m2 (MA 1 2), m2 (MB 3), m1 (MA 4 5))
  r1 <- try (evaluate (m1 (MB 6))) :: IO (Either SomeException Int)
  putStrLn (either (const "no field: exception") show r1)
  print (p1 (P 'x' 1), p2 (P True 2))
  let pr = (1 :: Int, 'a')
  print (fst pr, snd pr)
  print (evenOdd 10, evenOdd 7)
  print (divMod' 17 5)
  print (f2 (R 1 2 3 4 5 6 7 undefined))                     -- the other fields are not evaluated

  let t = T 1 "a" True
  print (selT0 t, selT1 t, selT2 t)
  print (selT0 (T 2 undefined undefined))
  print (map selT0 [T i "" False | i <- [1 .. 5]])
  r2 <- try (evaluate (selT0 undefined)) :: IO (Either ErrorCall Int)
  putStrLn (either (const "undefined record: exception") show r2)
