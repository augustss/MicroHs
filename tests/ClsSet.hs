module ClsSet where

-- Depth-combination coverage for class sets: heads mixing literal tuples
-- and class synonyms, up to depth 4 (counted as tuple nodes + synonym nodes
-- in the expanded chain).  Positions exercised: attached newtype deriving,
-- standalone deriving (DerNone / newtype / via), explicit forall+context
-- headers, instance heads, constraint contexts, and default declarations.

class A a where a :: a -> String
class B a where b :: a -> String
class C a where c :: a -> String
class D a where d :: a -> String
class E a where e :: a -> String
class F a where f :: a -> String

-- Representatives for newtype/via deriving.
instance A Int where a i = "a" ++ show i
instance B Int where b i = "b" ++ show i
instance C Int where c i = "c" ++ show i
instance D Int where d i = "d" ++ show i
instance E Int where e i = "e" ++ show i
instance F Int where f i = "f" ++ show i

-- Class-set synonyms, labelled by chain depth.
type KA  a = A a            -- 1: synonym of class               ~> A
type KB  a = KA a           -- 2: synonym of synonym             ~> A
type KAB a = (KA a, B a)    -- 3: syn of set containing syn      ~> (A, B)
type K4  a = KAB a          -- 4: syn of syn-of-set-of-syn       ~> (A, B)
type KC  a = C a            -- 1:                                ~> C
type KCD a = (KC a, D a)    -- 3:                                ~> (C, D)
type KB' a = B a            -- 1:                                ~> B
type KB2 a = KB' a          -- 2:                                ~> B
type KBD a = (KB2 a, D a)   -- 4: syn of set containing syn-of-syn ~> (B, D)

-- depth 1
newtype W1 = W1 Int deriving KA              -- attached, synonym element
newtype W2 = W2 Int
deriving newtype instance (A W2, B W2)       -- literal tuple

-- depth 2
newtype W3 = W3 Int
deriving newtype instance KB W3              -- synonym of synonym
newtype W4 = W4 Int deriving KAB             -- attached, synonym of set
newtype W5 = W5 Int
deriving newtype instance (KA W5, C W5)      -- tuple containing synonym

-- depth 3
newtype W6 = W6 Int
deriving newtype instance (KAB W6, C W6)     -- tuple containing syn-of-set
newtype W7 = W7 Int
deriving newtype instance (KA W7, (C W7, D W7))  -- nested tuple + synonym
newtype W8 = W8 Int
deriving via Int instance (KCD W8, E W8)     -- via, tuple + syn-of-set
newtype W9 = W9 Int
deriving instance (KA W9, KCD W9)            -- DerNone standalone

-- depth 4
newtype W10 = W10 Int
deriving newtype instance K4 W10             -- deepest synonym chain
newtype W11 = W11 Int
deriving newtype instance ((A W11, B W11), (C W11, D W11))  -- nested tuples
newtype W12 = W12 Int
deriving via Int instance (KCD W12, KAB W12) -- via, two syn-of-sets

-- explicit forall + constraint tuple + synonym-of-set head
newtype WP a = WP a
deriving newtype instance forall b . (A b, B b) => KAB (WP b)

-- instance head (pre-existing #519 mechanism), deep combos on data
-- the bundled signature is split per member: a,b ~> KAB, c ~> KC
data X = X
instance (KAB X, KC X) where
  a, b, c :: X -> String
  a _ = "aX"
  b _ = "bX"
  c _ = "cX"

-- deep synonym in a constraint context
ff :: KBD a => a -> String
ff x = b x ++ d x

-- default declaration through a deep synonym: registers under B and D
default KBD (Int)

main :: IO ()
main = do
  putStrLn $ a (W1 1)
  putStrLn $ a (W2 2) ++ b (W2 2)
  putStrLn $ a (W3 3)
  putStrLn $ a (W4 4) ++ b (W4 4)
  putStrLn $ a (W5 5) ++ c (W5 5)
  putStrLn $ a (W6 6) ++ b (W6 6) ++ c (W6 6)
  putStrLn $ a (W7 7) ++ c (W7 7) ++ d (W7 7)
  putStrLn $ c (W8 8) ++ d (W8 8) ++ e (W8 8)
  putStrLn $ a (W9 9) ++ c (W9 9) ++ d (W9 9)
  putStrLn $ a (W10 10) ++ b (W10 10)
  putStrLn $ a (W11 11) ++ b (W11 11) ++ c (W11 11) ++ d (W11 11)
  putStrLn $ a (W12 12) ++ b (W12 12) ++ c (W12 12) ++ d (W12 12)
  putStrLn $ a (WP 1) ++ b (WP 1)
  putStrLn $ a X ++ b X ++ c X
  putStrLn $ ff (W12 12)
  putStrLn $ b 5 ++ d 5
