module RecPatFields(main) where
-- The fields of a record pattern can hold any pattern, e.g. a parenthesized as-pattern.
data T = MkT { x :: Maybe Int, y :: (Int, [Int]) }
data U = U { t :: T, s :: String }

asPat :: T -> Maybe Int
asPat MkT { x = a@(Just _) } = a
asPat MkT { x = a@Nothing }  = a

asNested :: U -> (Maybe Int, [Int])
asNested U { t = MkT { x = a@(Just (-1)), y = (_, l@(_ : _)) } } = (a, l)
asNested U { t = MkT { x = a, y = p@(n, _) } } = (a, [n, fst p])

view1 :: T -> Int
view1 MkT { y = (length . snd -> 2), x = Just z } = z
view1 MkT { y = sum . snd -> n } = n

lazy :: T -> Int
lazy MkT { x = ~(Just n), y = !(0, _) } = 0
lazy MkT { x = ~(Just n) } = n

sig :: T -> Int
sig MkT { y = (n :: Int, _ :: [Int]) } = n

str :: U -> Bool
str U { s = "ab" } = True
str U { s = 'x' : _ } = True
str U { s = [_, _, _] } = True
str _ = False

main :: IO ()
main = do
  let mk = MkT
  print (asPat (mk (Just 1) (0, [])), asPat (mk Nothing (0, [])))
  print (asNested (U (mk (Just (-1)) (1, [2, 3])) ""))
  print (asNested (U (mk (Just 7) (4, [5])) ""))
  print (view1 (mk (Just 9) (0, [1, 2])), view1 (mk Nothing (0, [1, 2, 3])))
  print (lazy (mk Nothing (0, [])), lazy (mk (Just 3) (1, [])))
  print (sig (mk Nothing (8, [])))
  print (map (str . U (mk Nothing (0, []))) ["ab", "xyzzy", "123", "no"])
  let MkT { x = v@(Just w) } = mk (Just 5) (0, [])
  print (v, w)
  case mk (Just 6) (0, []) of MkT { x = q@(Just _) } -> print q
