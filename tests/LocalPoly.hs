module LocalPoly(main) where

main :: IO ()
main = do
  print $ f 1 ("a"::String)
  print $ g 1 ("a"::String)
  print $ f1 ('a', True) ()
  print $ f2 ('a', True)
  print $ f3 ('a', True) () (1 :: Int)
  print $ f4 ('a', True)
  print f5
  print f6

f :: forall b . Int -> b -> ((Int, b), (b, b))
f x b = (i x, i b)
  where
    i :: forall a . a -> (a, b)
    i a = (a, b)

g :: forall b . Int -> b -> ((Int, b), (b, b))
g x b = (i x, i b)
  where
    i a = (a, b)

-- Issue #639: constrained local function capturing outer meta-tyvars
f1 p = g
  where g x = (x == x, fst p, snd p)

f2 p = (g (), g 'x')
  where g x = (x == x, fst p == fst p, snd p)

f3 p = g
  where
    g x = h
      where h y = (x == x, y == y, fst p, snd p)

f4 p = (p == p, let g x = (x == x, fst p, snd p) in (g (), g 'z'))

-- Mutually recursive local bindings mentioning a subset of group tyvars
f5 = (h 'a', h True)
  where
    g x y = if False then (x, h y) else (x, y)
    h z = if False then snd (g undefined z) else z

f6 = (g 'a' (), g True (1 :: Int), h 'x', h False)
  where
    g x y = if False then (x, h y) else (x, y == y)
    h z = if False then snd (g undefined z) else z == z
