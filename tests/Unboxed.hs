-- Test fake unboxed tuples and sums
module Unboxed where
import Data.Typeable

f# :: Int -> (# Int, Int #)
f# x = (# x , x+1 #)

type T# = (# Int | Bool #)

g :: Int -> T#
g x = (# x | #)

h :: Bool -> Unboxed.T#
h x = (# | x #)

d :: (# Int | Bool #) -> String
d (# x | #) = show x
d (# | x #) = show x

-- Test that regular # and operators like (#-#) / (###) still work
(#) :: Int -> Int -> Int
x # y = 2*x - y

(#-#) :: Int -> Int -> Int
x #-# y = x - y

(###) :: Int -> Int -> Int
x ### y = x + y

main :: IO ()
main = do
  case Unboxed.f# 2 of
    (# x, y #) -> print (x, y)
  case Unboxed.f# 5 of
    (#q, r#) -> print (q, r)
  let k :: (Int) -> (# Int, Int#)
      k (x) = let y = x + 1 in (#x, y#)
  case k 7 of
    (#a, b#) -> print (a, b)
  putStrLn $ d $ g 2
  putStrLn $ d $ h True
  print ('a', 'b'#)
  print "abc"#
  print $ typeOf "ab"#
  print $ typeOf "ab"
  print $ 3 # 2
  print $ (#) 3 2
  print $ (3 #) 2
  print $ (# 2) 3
  print $ (#-#) 10 3
  print $ (###) 10 3
