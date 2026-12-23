-- Copyright 2023-2026 Lennart Augustsson
-- See LICENSE file for full license.
module Control.Monad(
  Functor(..),
  Monad(..),
  MonadFail(..),
  MonadPlus(..),
  mapM,
  mapM_,
  forM,
  forM_,
  sequence,
  sequence_,
  (=<<),
  (>=>),
  (<=<),
  forever,
  void,
  join,
  msum,
  mfilter,
  filterM,
  mapAndUnzipM,
  zipWithM,
  zipWithM_,
  foldM,
  foldM_,
  replicateM,
  replicateM_,
  guard,
  when,
  unless,
  liftM,
  liftM2,
  liftM3,
  liftM4,
  liftM5,
  ap,
  (<$!>),
  ) where
import qualified Prelude()              -- do not import Prelude
import Control.Applicative
import Control.Monad.Fail(MonadFail(..))
import Control.Monad.Internal
import Data.Foldable(Foldable, foldlM, forM_, mapM_, msum, sequenceA_, sequence_)
import Data.Functor((<$>))
import Data.OldList(unzip, zipWith)
import Data.Traversable(forM, mapM, sequence, sequenceA, traverse)

mapAndUnzipM :: forall m a b c . Applicative m => (a -> m (b, c)) -> [a] -> m ([b], [c])
mapAndUnzipM f xs = unzip <$> traverse f xs

zipWithM :: forall m a b c . Applicative m => (a -> b -> m c) -> [a] -> [b] -> m [c]
zipWithM f xs ys = sequenceA (zipWith f xs ys)

zipWithM_ :: forall m a b c . Applicative m => (a -> b -> m c) -> [a] -> [b] -> m ()
zipWithM_ f xs ys = sequenceA_ (zipWith f xs ys)

foldM :: forall t m b a . (Foldable t, Monad m) => (b -> a -> m b) -> b -> t a -> m b
foldM = foldlM

foldM_ :: forall t m b a . (Foldable t, Monad m) => (b -> a -> m b) -> b -> t a -> m ()
foldM_ f a xs = void (foldlM f a xs)
