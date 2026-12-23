-- Copyright 2023-2026 Lennart Augustsson
-- See LICENSE file for full license.
module Data.Either(module Data.Either) where
import qualified Prelude()              -- do not import Prelude
import Primitives
import Control.Applicative
import Control.Monad.Internal
import Data.Bool
import Data.Eq
import Data.Function
import Data.Functor
import Data.Int.Int
import Data.OldList(foldr)
import Data.Ord
import {-# SOURCE #-} Data.Typeable
import Text.Show

data Either a b = Left a | Right b
  deriving (Eq, Ord)

either :: forall a b r . (a -> r) -> (b -> r) -> Either a b -> r
either f _ (Left  a) = f a
either _ f (Right b) = f b

isLeft :: forall a b . Either a b -> Bool
isLeft (Left  _) = True
isLeft (Right _) = False

isRight :: forall a b . Either a b -> Bool
isRight (Left  _) = False
isRight (Right _) = True

instance (Show a, Show b) => Show (Either a b) where
  showsPrec p (Left  a) = showParen (p>=appPrec1) (showString "Left "  . showsPrec appPrec1 a)
  showsPrec p (Right b) = showParen (p>=appPrec1) (showString "Right " . showsPrec appPrec1 b)

instance Functor (Either a) where
  fmap _ (Left a) = Left a
  fmap f (Right b) = Right (f b)

instance Applicative (Either a) where
  pure b              = Right b
  Right f <*> Right x = Right (f x)
  Right _ <*> Left a  = Left a
  Left a  <*> _       = Left a

instance Monad (Either a) where
  Right b >>= k = k b
  Left a  >>= _ = Left a

partitionEithers :: [Either a b] -> ([a],[b])
partitionEithers = foldr (either left right) ([],[])
 where
  left  a ~(l, r) = (a:l, r)
  right a ~(l, r) = (l, a:r)

fromLeft :: a -> Either a b -> a
fromLeft a = either id (const a)

fromRight :: b -> Either a b -> b
fromRight b = either (const b) id

lefts :: [Either a b] -> [a]
lefts es = [ a | Left a <- es ]

rights :: [Either a b] -> [b]
rights es = [ b | Right b <- es ]
