module StaticPtrShare(main) where
import Data.Coerce
import Data.List(sort)
import Mhs.StaticPtr

-- A record update of a type with several constructors copies the
-- expression into each case; it is still one static pointer.
data R a = A { fld :: StaticPtr Int, val :: a } | B { fld :: StaticPtr Int }

upd :: R a -> R a
upd r = r { fld = static 42 }

-- The extra bindings of an instance for several classes are copied into
-- each class dictionary; it is still one static pointer.
class Describe a where
  describe :: a -> StaticPtr String

class Name a where
  name :: a -> StaticPtr String

data T = T

instance (Describe T, Name T) where
    describe _ = p
    name _ = p
  where
    p = static "T"

-- Local variables bound to closed expressions can be used, also more than once.
twice :: [StaticPtr (Int -> Int)]
twice = [static double, static (double . double)]
  where double x = x * 2

shared :: StaticPtr Int
shared = static (k + k)
  where k = length "abc"

chain :: StaticPtr Int
chain = static (b * b)
  where a = length "ab"
        b = a + a

loop :: StaticPtr (Int -> Int)
loop = static (\ n -> go n + go n)
  where go 0 = 0
        go n = 1 + go (n - 1)

newtype Age = Age Int

ages :: StaticPtr Int
ages = static (coerce (Age 1) + coerce (Age 2))

-- The forms of a definition are numbered in source order.
data Cmd = Inc | Dec
cmd :: Cmd -> StaticPtr String
cmd Dec = static "dec"
cmd Inc = static "inc"

main :: IO ()
main = do
  let pa = fld (upd (A (static 0) 'x'))
      pb = fld (upd (B (static 0) :: R Char))
  print (deRefStaticPtr pa, deRefStaticPtr pb, staticPtrName pa == staticPtrName pb)
  putStrLn (deRefStaticPtr (describe T))
  print (staticPtrName (describe T) == staticPtrName (name T))
  print (map (\ s -> deRefStaticPtr s 5) twice)
  print (deRefStaticPtr shared, deRefStaticPtr chain, deRefStaticPtr loop 3, deRefStaticPtr ages)
  putStrLn (staticPtrName (cmd Dec))
  putStrLn (staticPtrName (cmd Inc))
  mapM_ putStrLn (sort staticPtrNames)
