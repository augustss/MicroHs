-- The JIT.  The test is run with +RTS -j, so the functions that get hot are
-- compiled while they are used, also the ones of the compiler that compiles
-- this.  The output must be the same as without -j, which it trivially is in
-- a runtime without the JIT compiler.
-- Run it with +RTS -S -j100,5 -RTS to see how many nodes are compiled.
module JitAuto(main) where
import Control.Exception
import Data.IORef
import Data.List(sort)
import System.IO.Unsafe(unsafePerformIO)

nfib :: Int -> Int
nfib n = if n < 2 then 1 else nfib (n - 1) + nfib (n - 2) + 1

-- A loop.
sumTo :: Int -> Int -> Int
sumTo acc n = if n == 0 then acc else let a = acc + n in a `seq` sumTo a (n - 1)

-- Laziness: an infinite list.
primes :: [Int]
primes = sieve [2 ..]
  where sieve (p : xs) = p : sieve [ x | x <- xs, x `rem` p /= 0 ]
        sieve [] = []

-- Data, with functions that are not tail recursive.
data T = L | N T Int T

insert :: Int -> T -> T
insert x L = N L x L
insert x t@(N l y r) | x < y     = N (insert x l) y r
                     | x > y     = N l y (insert x r)
                     | otherwise = t

toList :: T -> [Int]
toList t = go t []
  where go L acc = acc
        go (N l x r) acc = go l (x : go r acc)

-- Sharing: the code must not evaluate a shared expression more often than
-- the graph does.  expensive counts its evaluations.
counter :: IORef Int
counter = unsafePerformIO (newIORef 0)

expensive :: Int -> Int
expensive x = unsafePerformIO (modifyIORef' counter (+ 1) >> return (x * 3))

-- g x does work, and is a function after that.
g :: Int -> Int -> Int
g x = let y = expensive x in \ z -> y + z

-- Same, but the lambda does not eta-reduce to a bare primop (tests eta-expansion
-- sharing in jc_dec when y occurs once inside a combinator/case PAP).
g2 :: Int -> Int -> Int
g2 x = let y = expensive x in \ z -> if z > 0 then y + z else 1

gCase :: Int -> Bool -> Int
gCase x = let y = expensive x in \ b -> if b then y else 1

shareFun :: Int -> Int
shareFun a = let f = g a in f 1 + f 2

shareFun2 :: Int -> Int
shareFun2 a = let f = g2 a in f 1 + f 2

shareFunCase :: Int -> Int
shareFunCase a = let f = gCase a in f True + f True

-- Recursive sharing across a single-occurrence lambda (exponential if sharing is lost).
twice :: (Int -> Int) -> Int
twice f = (f 1 + f 2) `rem` 1000

shareRec :: Int -> Int
shareRec n = if n == 0 then 1 else let y = shareRec (n - 1) in twice (\ z -> if z > 0 then y + z else 1)

shareVal :: Int -> Int
shareVal a = let v = expensive a in v + v

-- An exception from a function that is code by then.
safeDiv :: Int -> Int -> Int
safeDiv x y = if y == 0 then error "division by zero" else x `quot` y

main :: IO ()
main = do
  print (nfib 24)
  print (sumTo 0 60000)                 -- the numbers fit in 32 bits
  print (take 10 (drop 250 primes))
  let t = foldr insert L [ (i * 7919) `rem` 10007 | i <- [1 .. 20000] ]
  print (sum (toList t), length (toList t))
  let ss = sort [ show ((i * 7919) `rem` 10007) | i <- [1 .. 5000 :: Int] ]
  print (sum (map length ss), take 5 ss, lookup "999" (zip ss [1 :: Int ..]))
  print (sum (map shareFun [1 .. 20000]))
  n1 <- readIORef counter
  print n1
  print (sum (map shareVal [1 .. 20000]))
  n2 <- readIORef counter
  print (n2 - n1)
  print (sum (map shareFun2 [1 .. 20000]))
  n3 <- readIORef counter
  print (n3 - n2)
  print (sum (map shareFunCase [1 .. 20000]))
  n4 <- readIORef counter
  print (n4 - n3)
  print (sum [ shareRec (14 + i `rem` 2) | i <- [1 .. 3000 :: Int] ])
  r <- try (evaluate (sum (map (\ i -> safeDiv 1000 (i - 20000)) [1 .. 30000])))
  case r of
    Left (ErrorCall s) -> putStrLn ("caught: " ++ s)
    Right n            -> print n
  print (words (unwords (map show [1 .. 3000 :: Int])) == map show [1 .. 3000 :: Int])
