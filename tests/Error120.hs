module Error120(main) where
import Mhs.StaticPtr

-- A constraint of the enclosing function makes the expression not closed.
f :: Show a => StaticPtr (a -> String)
f = static show

main :: IO ()
main = putStrLn (deRefStaticPtr f True)
