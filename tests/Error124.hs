module Error124(main) where

-- A wildcard pattern type variable must not be generalized by a local binding.
f = case undefined of
  (_ :: a) ->
    let g x = (x == x, fst (undefined :: a), snd (undefined :: a))
    in  (g () :: (Bool, Int, Bool), g 'x' :: (Bool, Char, ()))

main :: IO ()
main = print f
