-- Copyright 2023-2026 Lennart Augustsson
-- See LICENSE file for full license.
module Data.List(
  -- * Basic functions
  module Data.List_Type,
  head,
  last,
  tail,
  init,
  uncons,
  unsnoc,
  singleton,
  null,
  length,

  -- * List transformations
  map,
  reverse,
  intersperse,
  intercalate,
  transpose,
  subsequences,
  permutations,

  -- * Reducing lists (folds)
  foldl,
  foldl',
  foldl1,
  foldl1',
  foldr,
  foldr',
  foldr1,
  foldr1',

  -- ** Special folds
  concat,
  concatMap,
  and,
  or,
  any,
  all,
  sum,
  product,
  maximum,
  minimum,

  -- * Building lists
  -- ** Scans
  scanl,
  scanl',
  scanl1,
  scanr,
  scanr1,

  -- ** Accumulating maps
  mapAccumL,
  mapAccumR,

  -- ** Infinite lists
  iterate,
  iterate',
  repeat,
  replicate,
  cycle,

  -- ** Unfolding
  unfoldr,

  -- * Sublists
  -- ** Extracting sublists
  take,
  drop,
  splitAt,
  takeWhile,
  takeWhileEnd,
  dropWhile,
  dropWhileEnd,
  span,
  spanUntil,
  break,
  splitWith,
  spanEnd,
  breakEnd,
  stripPrefix,
  stripSuffix,
  group,
  inits,
  tails,

  -- ** Predicates
  isPrefixOf,
  isSuffixOf,
  isInfixOf,
  isSubsequenceOf,

  -- * Searching lists
  -- ** Searching by equality
  elem,
  notElem,
  lookup,

  -- ** Searching with a predicate
  find,
  filter,
  partition,

  -- * Indexing lists
  (!?),
  (!!),
  elemIndex,
  elemIndices,
  findIndex,
  findIndices,

  -- * Zipping and unzipping lists
  zip, zip3, zip4, zip5, zip6, zip7,
  zipWith, zipWith3, zipWith4, zipWith5, zipWith6, zipWith7,
  unzip, unzip3, unzip4, unzip5, unzip6, unzip7,

  -- * Special lists
  -- ** Functions on strings
  lines,
  words,
  unlines,
  unwords,

  -- ** \"Set\" operations
  nub,
  delete,
  (\\),
  union,
  intersect,

  -- ** Ordered lists
  sort,
  sortOn,
  insert,

  -- * Generalized functions
  -- ** The \"By\" operations
  nubBy,
  deleteBy,
  deleteFirstsBy,
  unionBy,
  intersectBy,
  groupBy,
  sortBy,
  insertBy,
  maximumBy,
  minimumBy,

  -- ** The \"generic\" operations
  genericLength,
  genericTake,
  genericDrop,
  genericSplitAt,
  genericIndex,
  genericReplicate,
  ) where
import qualified Prelude()              -- do not import Prelude
import Data.List_Type hiding (concatMap)
import Data.Foldable(
  all, and, any, concat, concatMap, elem, find,
  foldl, foldl', foldl1, foldr, foldr', foldr1,
  length, maximum, maximumBy, minimum, minimumBy,
  notElem, null, or, product, sum,
  )
import Data.Traversable(
  mapAccumL, mapAccumR,
  )
import Data.OldList hiding (
  all, and, any, concat, concatMap, elem, find,
  foldl, foldl', foldl1, foldr, foldr', foldr1,
  length, maximum, maximumBy, minimum, minimumBy,
  notElem, null, or, product, sum,
  mapAccumL, mapAccumR,
  )
