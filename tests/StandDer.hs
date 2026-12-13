module StandDer where

data X = X
deriving instance Show X

data T a = A | B | C a | D (T a)
deriving instance (Show a) => Show (T a)

newtype Y = Y X
deriving newtype instance Show Y

newtype M a = M (Maybe a)
  deriving Show
deriving newtype instance Functor M

newtype Z = Z X
  deriving Show

newtype YY = YY X
deriving via Z instance Show YY

class C2 a b where
  c2 :: a -> b -> String

instance C2 Bool Int where
  c2 b i = "c2b " ++ show b ++ " " ++ show i

instance C2 Int Int where
  c2 a b = "c2i " ++ show (a + b)

-- Constraint synonym for a multi-param class, expanding to a tuple.
type SC a b = (C2 a b, Show b)

newtype W = W Int
deriving newtype instance SC Bool W

-- Standalone newtype deriving with forall + context and a synonym head.
newtype WP a = WP a
deriving newtype instance forall b . (C2 Bool b, Show b) => SC Bool (WP b)

-- Partially applied constraint synonym.
type SI b = C2 Int b
newtype W2 = W2 Int
deriving newtype instance SI W2

-- Tuple instance head on standalone deriving.
newtype W3 = W3 Int
deriving newtype instance (Show W3, Eq W3)

main :: IO ()
main = do
  print X
  print [A, B, C True, D A]
  print (Y X)
  print (fmap fromEnum (M (Just 'a')))
  print (YY X)
  print $ c2 True (W 3)
  print (W 4)
  print $ c2 True (WP (5::Int))
  print (WP (6::Int))
  print $ c2 (7::Int) (W2 8)
  print (W3 9)
  print (W3 9 == W3 10)
