-- Copyright 2023-2026 Lennart Augustsson
-- See LICENSE file for full license.
module MicroHs.WordSet(
  WordSet,
  empty, member, insert, fromList, toList
  ) where
import qualified Prelude(); import MHSPrelude
import qualified Mhs.WordMap as M

newtype WordSet = W (M.WordMap ())

empty :: WordSet
empty = W M.empty

member :: Word -> WordSet -> Bool
member k (W m) =
  case M.lookup k m of
    Nothing -> False
    Just _  -> True

insert :: Word -> WordSet -> WordSet
insert k (W m) = W (M.insert k () m)

fromList :: [Word] -> WordSet
fromList is = W $ M.fromList (map (\ x -> (x, ())) is)

toList :: WordSet -> [Word]
toList (W m) = map fst (M.toList m)
