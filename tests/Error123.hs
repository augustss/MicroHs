module Error123(main) where
import Mhs.StaticPtr

-- A static form inside a static form can not use the variables of the outer one.
f :: StaticPtr (Int -> StaticPtr Int)
f = static (\ y -> static y)

main :: IO ()
main = print (deRefStaticPtr (deRefStaticPtr f 1))
