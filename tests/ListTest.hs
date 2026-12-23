module ListTest(module ListTest) where

import Control.Monad
import Data.Foldable
import Data.List
import qualified Data.OldList as OldList
import Data.Traversable

oldLen :: [a] -> Int
oldLen = OldList.length

oldElem :: Eq a => a -> [a] -> Bool
oldElem = OldList.elem

oldMapAccumL :: (s -> a -> (s, b)) -> s -> [a] -> (s, [b])
oldMapAccumL = OldList.mapAccumL

-- Unannotated top-level and local where-bindings with Foldable + OverloadedStrings
topElem c = c `elem` "abc"

whereElem :: String -> Bool
whereElem (c:s) = isSym c && all isSym s
  where isSym x = x `elem` "abc"
whereElem [] = True

nestedElem (c:s) = isSym c && all isSym s
  where isSym x = x `elem` "abc"
nestedElem [] = True

-- Unannotated polymorphic Foldable binding must stay polymorphic (not default to [])
polyLen x = length x

main :: IO ()
main = do
  print $ sum [1, 2, 3 :: Int]
  print $ product [1, 2, 3, 4 :: Int]
  print $ and [True]
  print $ and [True, False]
  print $ [2] `isInfixOf` [1, 2, 3 :: Int]
  -- elem and notElem are infix 4, so ++ binds tighter
  print $ 3 `elem` [1, 2] ++ [3 :: Int]
  print $ 3 `notElem` [1, 2] ++ [3 :: Int]
  -- Data.List re-exports polymorphic Foldable / Traversable operations
  -- without clashing with Prelude, Data.Foldable, or Data.Traversable.
  print $ length (Just (1 :: Int))
  print $ null (Nothing :: Maybe Int)
  print $ elem (2 :: Int) (Just 2)
  print $ notElem (2 :: Int) (Just 1)
  print $ sum (Just (3 :: Int))
  print $ product (Just (4 :: Int))
  print $ find (> (1 :: Int)) (Just 2)
  print $ and (Just True)
  print $ or (Just False)
  print $ any (> (1 :: Int)) (Just 2)
  print $ all (> (1 :: Int)) (Just 2)
  print $ concat (Just [1, 2 :: Int])
  print $ concatMap (\x -> [x, x]) (Just (1 :: Int))
  print $ maximum (Just (5 :: Int))
  print $ minimum (Just (5 :: Int))
  print $ maximumBy (flip compare) (Just (5 :: Int))
  print $ minimumBy (flip compare) (Just (5 :: Int))
  print $ foldl (+) (1 :: Int) (Just 2)
  print $ foldl' (+) (1 :: Int) (Just 2)
  print $ foldr (+) (1 :: Int) (Just 2)
  print $ foldr' (+) (1 :: Int) (Just 2)
  print $ foldl1 (-) (Just (5 :: Int))
  print $ foldr1 (-) (Just (5 :: Int))
  print $ mapAccumL (\s x -> (s + x, s)) (10 :: Int) (Just 3)
  print $ mapAccumR (\s x -> (s + x, s)) (10 :: Int) (Just 3)
  -- Defaulting of Foldable to [] with OverloadedStrings
  print $ 'b' `elem` "abc"
  print $ length "hello"
  print $ null "abc"
  print $ any (> 'a') "abc"
  -- Data.OldList keeps monomorphic list operations
  print $ oldLen [1, 2, 3 :: Int]
  print $ oldElem (2 :: Int) [1, 2, 3]
  print $ oldMapAccumL (\s x -> (s + x, s)) (0 :: Int) [1, 2, 3]
  -- Prelude and Control.Monad re-export polymorphic Foldable / Traversable ops
  print =<< mapM (\x -> return (x + 1)) (Just (10 :: Int))
  print =<< sequence (Just (return (20 :: Int)))
  print =<< forM (Just (30 :: Int)) (\x -> return (x + 1))
  mapM_ print (Just (40 :: Int))
  sequence_ (Just (print (41 :: Int)))
  forM_ (Just (42 :: Int)) print
  print (msum (Just (Just (50 :: Int))))
  print =<< foldM (\s x -> return (s + x)) (100 :: Int) (Just 5)
  foldM_ (\s x -> print (s + x) >> return (s + x)) (200 :: Int) (Just 6)
  print =<< ((+ 1) <$!> return (70 :: Int))
  -- Defaulting of Foldable/Traversable with OverloadedStrings on mapM_/mapM
  mapM_ print "hi"
  putStrLn =<< mapM return "ok"
  -- Unannotated top-level and local bindings with Foldable defaulting
  print (topElem 'a', topElem 'z')
  print (whereElem "ab", whereElem "az")
  print (nestedElem "ab", nestedElem "az")
  print (polyLen [1, 2, 3 :: Int], polyLen (Just (1 :: Int)))
