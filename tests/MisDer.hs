module MisDer where
newtype W = W Int
newtype X = X Int
deriving newtype instance (Show W, Eq X)
