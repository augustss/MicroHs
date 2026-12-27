{-# LANGUAGE AllowAmbiguousTypes, DefaultSignatures, DeriveAnyClass, PolyKinds, ScopedTypeVariables, TypeApplications #-}
module AmbigDflt(main) where
import Data.Kind (Type, Constraint)
import Data.Proxy (Proxy(..))

-- Basic ambiguous default method
class C s where
  m1 :: Int -> Int
  m2 :: Int -> Int
  m2 x = m1 @s x + 1

instance C Char where
  m1 x = x * 2

-- Polymorphic instance omitting ambiguous default
instance C a => C [a] where
  m1 x = m1 @a x + 10

-- 0-arg ambiguous default method
class Z s where
  z1 :: Int
  z2 :: Int
  z2 = z1 @s + 1

instance Z Char where
  z1 = 41

-- Mutually recursive ambiguous defaults
class Mut s where
  mut1 :: Int -> Int
  mut2 :: Int -> Int
  mut1 = mut2 @s
  mut2 = mut1 @s

instance Mut Int where
  mut1 x = x + 3

instance Mut Bool where
  mut2 x = x + 7

-- Multi-parameter class
class M a b where
  mf :: b -> Int
  mg :: b -> Int
  mg x = mf @a x + 1

instance M Char Bool where
  mf True = 41
  mf False = 0

-- Higher-kinded class
class HK (f :: Type -> Type) where
  hk1 :: Int
  hk2 :: Int
  hk2 = hk1 @f + 1

instance HK Maybe where
  hk1 = 41

-- Polykinded class with default method
type PK :: forall (k :: Kind) . k -> Constraint
class PK a where
  pk1 :: Proxy a -> Int
  pk2 :: Proxy a -> Int
  pk2 p = pk1 p + 1

instance PK Int where
  pk1 _ = 10

instance PK Maybe where
  pk1 _ = 20

-- DefaultSignatures + ambiguous param + deriving anyclass
class Tag a where
  tagOf :: Int
  default tagOf :: (Bounded a, Enum a) => Int
  tagOf = fromEnum (maxBound :: a)

data Color = Red | Green | Blue deriving (Bounded, Enum) deriving anyclass Tag

-- Inner forall shadowing instance tyvar name
class Sh s where
  sh1 :: forall a . a -> (a, Int)
  sh2 :: forall a . a -> (a, Int)
  sh2 x = sh1 @s x

instance Sh [a] where
  sh1 x = (x, 77)

main :: IO ()
main = do
  print (m2 @Char 20)
  print (m2 @[Char] 20)
  print (z2 @Char)
  print (mut2 @Int 10, mut1 @Bool 10)
  print (mg @Char True, mg @Char False)
  print (hk2 @Maybe)
  print (pk2 (Proxy :: Proxy Int), pk2 (Proxy :: Proxy Maybe))
  print (tagOf @Color)
  print (sh2 @[Int] "hi")
