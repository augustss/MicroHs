module ClsSetExpA (P(..), Q(..), R(..), PQR(..), KPQ, default PQR) where

class P a where p :: a -> String
class Q a where q :: a -> String
class R a where r :: a -> String

instance P Int where p i = "p" ++ show i
instance Q Int where q i = "q" ++ show i
instance R Int where r i = "r" ++ show i

type PQ  a = (P a, Q a)     -- depth 2: synonym of set
type PQR a = (PQ a, R a)    -- depth 4: syn of set containing syn-of-set
type KPQ a = PQ a           -- depth 3: syn of syn-of-set

-- deep synonym in a default declaration: registers under P, Q, R
default PQR (Int)
