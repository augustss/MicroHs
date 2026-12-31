module TopMR(main) where
import Data.IORef
import System.IO.Unsafe

default (Integer, Double)

-- Signed usage before MR binding
useBefore :: Double -> Double
useBefore y = xBefore + y

xBefore = 1

-- Signed usage after MR binding
xAfter = 2

useAfter :: Double -> Double
useAfter y = xAfter + y

-- Qualified self-reference from signed binding
xQual = 3

useQual :: Double -> Double
useQual y = TopMR.xQual + y

-- Unused MR binding defaults at end of module (to Integer)
xDefault = 4

-- Polymorphic syntactic function referencing MR binding, unified by signed def
xVia = 5
addVia y = xVia + y

useVia :: Double -> Double
useVia = addVia

-- Mutually recursive MR binding with syntactic function
mrMut = fMut 0
fMut y = if y > 0 then mrMut + y else 6

useMut :: Double -> Double
useMut = fMut

-- Unconstrained pattern binding stays polymorphic
emptyList = []

-- Verify top-level MR binding is shared (evaluated once, not per use)
{-# NOINLINE counter #-}
counter :: IORef Int
counter = unsafePerformIO (newIORef 0)

sharedNum = unsafePerformIO (modifyIORef' counter (+ 1) >> pure 10) + 1

useShared1 :: Double -> Double
useShared1 y = sharedNum + y

useShared2 :: Double -> Double
useShared2 y = sharedNum * y

main :: IO ()
main = do
  print (useBefore 0.5)
  print (useAfter 0.5)
  print (useQual 0.5)
  print xDefault
  print (useVia 0.5)
  print (useMut 0.5)
  print (1 : emptyList :: [Int], 'a' : emptyList)
  print (useShared1 0.5, useShared2 2.0, useShared1 2.5)
  print =<< readIORef counter
