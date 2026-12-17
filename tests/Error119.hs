module Error119(main) where
import Mhs.StaticPtr

-- The expression of a static form must be closed.
f :: Int -> StaticPtr Int
f x = static x

main :: IO ()
main = print (deRefStaticPtr (f 1))
