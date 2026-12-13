module ClsSetExp(main) where
import ClsSetExpA

-- deep synonym in a constraint context, imported
g :: KPQ a => a -> String
g x = p x ++ q x

main :: IO ()
main = do
  putStrLn $ g (5::Int)   -- methods exported via PQR(..)
  putStrLn $ p 5          -- defaults exported via 'default PQR'
  putStrLn $ q 6
  putStrLn $ r 7
