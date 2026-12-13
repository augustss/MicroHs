module AmbBind() where
class C1 a where { m :: a }
class C2 a where { m :: a }
instance (C1 Int, C2 Int) where { m = 1 }
