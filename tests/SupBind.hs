module SupBind() where
class C1 a where { m1 :: a }
class C2 a where { m2 :: a }
instance (C1 Int, C2 Int) where { z = 1 }
