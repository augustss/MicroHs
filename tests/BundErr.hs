module BundErr() where
class C1 a where { m1 :: a -> String }
class C2 a
instance (C1 Int, C2 Int) where { m1, z :: Int -> String }
