module Error122(main) where
import Mhs.StaticPtr

-- A local variable bound to an expression that is not closed.
f :: Int -> StaticPtr Int
f x = static y
  where y = x + 1

main :: IO ()
main = print (deRefStaticPtr (f 1))
