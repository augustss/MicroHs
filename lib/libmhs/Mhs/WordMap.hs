-- Copyright 2023 Lennart Augustsson
-- See LICENSE file for full license.
module Mhs.WordMap(
  WordMap,
  empty, lookup, insert, fromList, toList, insertWith, (!), keys
  ) where
import qualified Prelude(); import MiniPrelude hiding(lookup)
import Data.Bits((.&.), unsafeShiftR)
import Data.Word(Word)

data WordMap a
  = Empty
  | Leaf Word a
  | Node (WordMap a) (WordMap a) (WordMap a) (WordMap a)
  --Xderiving (Show)
instance Show a => Show (WordMap a) where
  showsPrec p m = showParen (p > 0) $ showsPrec 10 (toList m)

div4 :: Word -> Word
div4 i = i `unsafeShiftR` 2

mod4 :: Word -> Word
mod4 i = i .&. 3

empty :: forall a . WordMap a
empty = Empty

lookup :: forall a . Word -> WordMap a -> Maybe a
lookup k am =
  case am of
    Empty -> Nothing
    Leaf i a -> if k == i then Just a else Nothing
    Node m0 m1 m2 m3 ->
      let
        d = div4 k
        m = mod4 k
      in      if 0 == m then lookup d m0
         else if 1 == m then lookup d m1
         else if 2 == m then lookup d m2
         else                lookup d m3

insert :: forall a . Word -> a -> WordMap a -> WordMap a
insert = insertWith const

fromList :: forall a . [(Word, a)] -> WordMap a
fromList = foldr (uncurry insert) empty

-- XXX There must be a better way
toList :: forall a . WordMap a -> [(Word, a)]
toList am =
  let
    f o (k, a) = (k*4 + o, a)
  in
    case am of
      Empty -> []
      Leaf l a -> [(l, a)]
      Node m0 m1 m2 m3 ->
        map (f 0) (toList m0) `merge`
        map (f 1) (toList m1) `merge`
        map (f 2) (toList m2) `merge`
        map (f 3) (toList m3)

merge :: forall a . [(Word, a)] -> [(Word, a)] -> [(Word, a)]
merge [] ys = ys
merge xs [] = xs
merge xxs@(xa@(x,_):xs) yys@(yb@(y,_):ys) = if x < y then xa : merge xs yys else yb : merge xxs ys

keys :: forall a . WordMap a -> [Word]
keys = map fst . toList

(!) :: forall a . WordMap a -> Word -> a
(!) m k =
  case lookup k m of
    Just i -> i
    Nothing -> error "Mhs.WordMap.!"

insertWith :: forall a . (a -> a -> a) -> Word -> a -> WordMap a -> WordMap a
insertWith comb ak a =
  let
    ins k am =
      case am of
        Empty -> Leaf k a
        Leaf i b ->
          if k == i then
            Leaf k (comb a b)
          else
            ins k $ single i b
        Node m0 m1 m2 m3 ->
          let
            d = div4 k
            m = mod4 k
          in      if 0 == m then Node (ins d m0) m1 m2 m3
             else if 1 == m then Node m0 (ins d m1) m2 m3
             else if 2 == m then Node m0 m1 (ins d m2) m3
             else                Node m0 m1 m2 (ins d m3)
  in ins ak

single :: Word -> a -> WordMap a
single k a =
  let
    m = mod4 k
    d = div4 k
    l = Leaf d a
  in      if 0 == m then Node l     Empty Empty Empty
     else if 1 == m then Node Empty l     Empty Empty
     else if 2 == m then Node Empty Empty l     Empty
     else                Node Empty Empty Empty l
