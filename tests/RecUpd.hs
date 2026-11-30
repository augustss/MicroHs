module RecUpd(main) where
import Control.Exception
import Data.Proxy
import Data.Records

-- Record updates.  An update of a lazy field of a type with one constructor
-- uses the U_n_j combinator, which shares the part of the record before the field.

data R = R { f1, f2, f3, f4, f5, f6, f7, f8 :: Int }
  deriving Show
data One = One { o1 :: Int } deriving Show
data S = S { s1 :: !Int, s2 :: Int } deriving Show           -- a strict field is not updated with U
data M = MA { m1 :: Int, m2 :: Int } | MB { m2 :: Int } deriving Show
data P a = P { p1 :: a, p2 :: Int } deriving Show            -- type changing update
newtype N = N { unN :: Int } deriving Show
data Q = Q { q1 :: Int, q2 :: Int } deriving Show

r0 :: R
r0 = R 1 2 3 4 5 6 7 8

-- A hand written update, the field variable is shadowed by the lambda.
setq2 :: Q -> Int -> Q
setq2 q = case q of Q a b -> \ b -> Q a b

-- Not an update, the constructor is rebuilt with another field order.
swapQ :: Q -> Q
swapQ q = case q of Q a b -> Q b a

-- Many updates, which allocate and GC.
loop :: Int -> R -> R
loop 0 r = r
loop n r = let r' = r { f8 = f8 r + n, f1 = n } in f8 r' `seq` loop (n - 1) r'

-- The combinator used directly, so the runtime is tested whatever the compiler generates.
data T = T Int String Bool deriving Show
updT0 :: T -> Int -> T
updT0 = _primitive "U_3_0"
updT1 :: T -> String -> T
updT1 = _primitive "U_3_1"
updT2 :: T -> Bool -> T
updT2 = _primitive "U_3_2"

main :: IO ()
main = do
  print (r0 { f1 = 101 })
  print (r0 { f4 = 104 })
  print (r0 { f8 = 108 })
  print (r0 { f1 = 0, f8 = 0 })
  print r0                                                   -- unchanged
  let r3 = r0 { f3 = 33 }
      r4 = r3 { f3 = 333 }
  print (r4 { f4 = 44 })
  print (loop 100000 r0)
  print (One 1, (One 1) { o1 = 2 })
  print ((S 1 2) { s1 = 10 }, (S 1 2) { s2 = 20 })
  r1 <- try (evaluate ((S 1 2) { s1 = undefined })) :: IO (Either ErrorCall S)
  putStrLn (either (const "strict field: exception") show r1)
  print (s1 ((S 1 2) { s2 = undefined }))                    -- a lazy field is not evaluated
  print ((MA 1 2) { m2 = 3 }, (MB 1) { m2 = 4 })
  print ((P 'x' 1) { p1 = True }, (P 'x' 1) { p2 = 2 })
  print ((N 1) { unN = 2 })
  print (setq2 (Q 1 2) 9, swapQ (Q 1 2))
  let set5 = setField (Proxy :: Proxy "f5") r0               -- a partial application
  print (f5 (set5 55), f5 (set5 555), f6 (set5 0))

  let t = T 1 "a" True
  print (updT0 t 2, updT1 t "b", updT2 t False, t)
  print (updT2 (updT1 (updT0 t 3) "c") False)
  case updT1 (T 1 undefined True) "d" of T x y z -> print (x, y, z)
  case updT0 (T undefined "e" False) 4 of T x y z -> print (x, y, z)
  r2 <- try (evaluate (updT0 undefined 5)) :: IO (Either ErrorCall T)
  putStrLn (either (const "undefined record: exception") show r2)
