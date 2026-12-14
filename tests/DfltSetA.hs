module DfltSetA (C(..), D(..), S, default S) where
class C a where c :: a -> String
class D a where d :: a -> String
instance C Int where c i = "c" ++ show i
instance D Int where d i = "d" ++ show i
type S a = (C a, D a)
default S (Int)
