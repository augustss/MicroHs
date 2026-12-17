module Error121(main) where
import Mhs.StaticPtr

-- static must be applied to an expression.
f :: (Int -> StaticPtr Int) -> Int
f g = deRefStaticPtr (g 1)

main :: IO ()
main = print (f static)
