module IntegerChain(main) where

-- Long chains of lazy Integer additions must not overflow the C stack.
fibs :: [Integer]
fibs = 0 : 1 : zipWith (+) fibs (tail fibs)

main :: IO ()
main = do
  print (foldr (+) 0 [1 .. 10000 :: Integer])
  print (foldl (+) 0 [1 .. 10000 :: Integer])
  print (length (show (fibs !! 20000)))
