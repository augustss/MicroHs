-- Copyright 2023 Lennart Augustsson
-- See LICENSE file for full license.
module MicroHs.IntSet(
  IntSet,
  empty, member, insert, fromList, toList
  ) where
import qualified Prelude(); import MHSPrelude
import qualified Mhs.WordMap as M

newtype IntSet = I (M.WordMap ())

empty :: IntSet
empty = I M.empty

member :: Int -> IntSet -> Bool
member k (I m) =
  case M.lookup (fromIntegral k) m of
    Nothing -> False
    Just _  -> True

insert :: Int -> IntSet -> IntSet
insert k (I m) = I (M.insert (fromIntegral k) () m)

fromList :: [Int] -> IntSet
fromList is = I $ M.fromList (map (\ x -> (fromIntegral x, ())) is)

toList :: IntSet -> [Int]
toList (I m) = map (fromIntegral . fst) (M.toList m)
