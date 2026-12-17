module StaticPtrMore(main) where
import Data.List(sort)
import Data.Typeable
import Mhs.StaticPtr

class Named a where
  name :: a -> StaticPtr String
  -- A static form in a class default method.
  nameLen :: a -> StaticPtr (String -> Int)
  nameLen _ = static length

-- A static form in an instance method.
instance Named Bool where
  name _ = static "Bool"

-- A static form in a where-bound function.
pw :: StaticPtr Int
pw = p
  where p = static (6 * 7)

-- A program's own 'static' is not the keyword.
own :: (Int -> Int) -> Int
own static = static 1

main :: IO ()
main = do
  putStrLn (deRefStaticPtr (name True))
  print (deRefStaticPtr (nameLen True) "abc")
  print (deRefStaticPtr pw)
  print (own (+ 1))
  print (typeRep (Proxy :: Proxy (StaticPtr Int)))
  mapM_ putStrLn (sort staticPtrNames)
