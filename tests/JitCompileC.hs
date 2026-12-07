-- The JIT compiler of the runtime, see Mhs.CompileC.
-- compile gives the function itself when the runtime has no JIT compiler
-- for the machine, so the output is the same everywhere.
-- Run it with +RTS -dj -RTS to see the code.
module JitCompileC(main) where
import Data.Bits
import Data.Constraint
import Data.Int(Int64)
import Data.Word
import Foreign.Marshal.Array
import Foreign.Ptr
import Control.Concurrent(forkIO, killThread, threadDelay)
import Control.Exception(ArithException, evaluate, try)
import Control.Monad(void)
import Mhs.CompileC
import System.Directory(removeFile)
import System.IO.Serialize(writeSerialized, readSerialized)
import Primitives(IOArray, AnyType, primArrAlloc,
                  primDoubleFromInt, primDoubleFromWord, primDoubleFromInt64, primDoubleToInt,
                  primFloatFromInt, primFloatFromWord, primFloatFromInt64, primFloatToInt,
                  primFloatToDouble, primDoubleToFloat,
                  primIntToInt64, primInt64ToInt, primWordToWord64, primWord64ToWord,
                  primWord64ToDoubleRaw, primWord64FromDoubleRaw, primWordToFloatRaw, primWordFromFloatRaw)
import System.IO.Unsafe(unsafePerformIO)
import System.Mem(performGC)
import Unsafe.Coerce(unsafeCoerce)

foo :: (Int -> Int) -> Int -> Int
foo f x = f (f (f x))

nfib :: Int -> Int
nfib n = if n < 2 then 1 else nfib (n - 1) + nfib (n - 2) + 1

nfibI :: Integer -> Integer
nfibI n = if n < 2 then 1 else nfibI (n - 1) + nfibI (n - 2) + 1

nfibO :: (Num a, Ord a) => a -> a
nfibO n = if n < 2 then 1 else nfibO (n - 1) + nfibO (n - 2) + 1

nfibD :: Dict (Num a, Ord a) -> a -> a
nfibD Dict = nfibO

dictInt :: Dict (Num Int, Ord Int)
dictInt = Dict

nfibLet :: Int -> Int
nfibLet n =
  let n1 = n - 1
  in  if n1 < 1 then 1 else nfibLet n1 + nfibLet (n - 2) + 1

data Tree = Leaf Int | Node Tree Tree

mkTree :: Int -> Tree
mkTree 0 = Leaf 1
mkTree n = Node (mkTree (n - 1)) (mkTree (n - 1))

sumTree :: Tree -> Int
sumTree (Leaf x)   = x
sumTree (Node l r) = sumTree l + sumTree r

addToAll :: Int -> [Int] -> [Int]
addToAll k = map (k +)

nonTailCase :: Maybe Int -> Int
nonTailCase mx = 10 + case mx of
  Nothing -> 0
  Just x  -> x * 2

pickFun :: Bool -> Int -> Int -> Int
pickFun b x = case b of
  True  -> (x +)
  False -> (x -)

-- A loop that does not end, when m is negative.
spinTo :: Int -> Int -> Int
spinTo m n = if n == m then n else spinTo m (n + 1)

plus1 :: Int -> Int
plus1 = (+ 1)

add3 :: Int -> Int -> Int -> Int
add3 x y z = x + y * z

inc3 :: Int -> Int
inc3 x = x + 3

mulAdd :: Int -> Int -> Int
mulAdd k x = x * k + 1

-- Functions that use other functions, which are compiled ones in the test.
useBoth :: (Int -> Int) -> (Int -> Int) -> (Int -> Int) -> Int -> Int
useBoth inc nf f x = f (inc x) + nf (inc 2)

twice :: (Int -> Int -> Int -> Int) -> (Int -> Int) -> Int -> Int
twice add inc x = add x x (inc x)

viaPap :: (Int -> Int) -> Int -> Int
viaPap p z = p z + 1

-- seq of a shared variable (a Let1) whose value is a constructor with fields.
letSeq :: Int -> Int
letSeq n = let xs = replicate n n in xs `seq` (length xs + sum xs)

-- seq of a list parameter in a self loop.
loopSeq :: [Int] -> Int -> Int
loopSeq xs n = case n of
  0 -> seq xs (length xs)
  _ -> seq xs (loopSeq xs (n - 1))

-- Double and Float arithmetic and comparisons.
nfibDbl :: Double -> Double
nfibDbl n = if n < 2 then 1 else nfibDbl (n - 1) + nfibDbl (n - 2) + 1

sumFlt :: Float -> Float -> Float
sumFlt acc x = if x <= 0 then acc else sumFlt (acc + x * 0.5) (x - 1)

arithDbl :: Double -> Double -> Double
arithDbl x y = let z = x * y - x / y in if z > 0 then negate z + 1 else z

arithFlt :: Float -> Float -> Float
arithFlt x y = let z = x * y - x / y in if z > 0 then negate z + 1 else z

-- Each comparison that is True sets a bit.  With a NaN only /= is True.
cmpDbl :: Double -> Double -> Int
cmpDbl x y =
  (if x < y then 1 else 0) + (if x <= y then 2 else 0) + (if x > y then 4 else 0) +
  (if x >= y then 8 else 0) + (if x == y then 16 else 0) + (if x /= y then 32 else 0)

cmpFlt :: Float -> Float -> Int
cmpFlt x y =
  (if x < y then 1 else 0) + (if x <= y then 2 else 0) + (if x > y then 4 else 0) +
  (if x >= y then 8 else 0) + (if x == y then 16 else 0) + (if x /= y then 32 else 0)

dblPairs :: [(Double, Double)]
dblPairs = [(1, 2), (2, 1), (2, 2), (nan, 1), (1, nan)] where nan = 0 / 0

fltPairs :: [(Float, Float)]
fltPairs = [(1, 2), (2, 1), (2, 2), (nan, 1), (1, nan)] where nan = 0 / 0

-- Int64 and Word64 arithmetic and comparisons.
nfibI64 :: Int64 -> Int64
nfibI64 n = if n < 2 then 1 else nfibI64 (n - 1) + nfibI64 (n - 2) + 1

arithI64 :: Int64 -> Int64 -> Int64
arithI64 x y =
  let z = x * y - ((x .&. y) `xor` (x .|. y)) + unsafeShiftL x 3 - unsafeShiftR y 1
  in  if z > 0 then negate z else complement z

arithW64 :: Word64 -> Word64 -> Word64
arithW64 x y =
  let z = x * y - ((x .&. y) `xor` (x .|. y)) + unsafeShiftL x 3 - unsafeShiftR y 1
  in  if z > 10 then negate z else complement z

cmpI64 :: Int64 -> Int64 -> Int
cmpI64 x y =
  (if x < y then 1 else 0) + (if x <= y then 2 else 0) + (if x > y then 4 else 0) +
  (if x >= y then 8 else 0) + (if x == y then 16 else 0) + (if x /= y then 32 else 0)

cmpW64 :: Word64 -> Word64 -> Int
cmpW64 x y =
  (if x < y then 1 else 0) + (if x <= y then 2 else 0) + (if x > y then 4 else 0) +
  (if x >= y then 8 else 0) + (if x == y then 16 else 0) + (if x /= y then 32 else 0)

i64Pairs :: [(Int64, Int64)]
i64Pairs = [(1, 2), (2, 1), (2, 2), (-1, 1), (1, -1)]

w64Pairs :: [(Word64, Word64)]
w64Pairs = [(1, 2), (2, 1), (2, 2), (maxBound, 1), (1, maxBound)]

-- quot and rem, which raise an exception for division by 0,
-- and quot also for minBound by -1 (but rem by -1 is 0).
divInt :: Int -> Int -> Int
divInt x y = quot x y * 1000 + rem x y

remInt :: Int -> Int -> Int
remInt x y = rem x y + 1

divWord :: Word -> Word -> Word
divWord x y = quot x y * 1000 + rem x y

divI64 :: Int64 -> Int64 -> Int64
divI64 x y = quot x y * 1000 + rem x y

remI64 :: Int64 -> Int64 -> Int64
remI64 x y = rem x y + 1

divW64 :: Word64 -> Word64 -> Word64
divW64 x y = quot x y * 1000 + rem x y

-- The arithmetic conversions.
convD :: Int -> Word -> Int64 -> Float -> Double
convD i w l f = primDoubleFromInt i + primDoubleFromWord w + primDoubleFromInt64 l * 2 + primFloatToDouble f * 4

convF :: Int -> Word -> Int64 -> Double -> Float
convF i w l d = primFloatFromInt i + primFloatFromWord w + primFloatFromInt64 l * 2 + primDoubleToFloat d * 4

-- Out of range values (and NaN) give what the C casts in the runtime give.
convI :: Double -> Float -> Int
convI d f = primDoubleToInt d + primFloatToInt f * 3

convI64 :: Int -> Word -> Int64 -> Word64 -> (Int64, Word64, Int, Word)
convI64 i w l u =
  (primIntToInt64 i * 3, primWordToWord64 w * 3, primInt64ToInt l * 3, primWord64ToWord u * 3)

testConvs :: (Int -> Word -> Int64 -> Float -> Double) -> (Int -> Word -> Int64 -> Double -> Float) ->
             (Double -> Float -> Int) -> IO ()
testConvs cD cF cI = do
  print [cD 1 2 3 0.5, cD (-1) maxBound (-3) 1.5e10, cD minBound 0 minBound (-0.25)]
  print [cF 1 2 3 0.5, cF (-1) maxBound (-3) 1.5e10, cF minBound 0 minBound (-0.25)]
  print [cI 1.9 2.9, cI (-1.9) (-2.9), cI 1e30 0, cI (-1e30) 0, cI (0 / 0) 0, cI 0 (0 / 0), cI 0 1e30]

-- The raw bit casts.
bitsD :: Double -> Word64
bitsD d = primWord64FromDoubleRaw (d * 2) + 1

fromBitsD :: Word64 -> Double
fromBitsD w = primWord64ToDoubleRaw (w + 1) * 2

bitsF :: Float -> Word
bitsF f = primWordFromFloatRaw (f * 2) + 1

fromBitsF :: Word -> Float
fromBitsF w = primWordToFloatRaw (w + 1) * 2

-- The upper half of the payload of a Float value node is undefined,
-- and primWordFromFloatRaw only uses the lower half.  testRaw makes
-- such Floats from Words with unsafeCoerce.
rawF :: Float -> Word
rawF f = primWordFromFloatRaw f + 1

testRaw :: (Double -> Word64) -> (Word64 -> Double) -> (Float -> Word) -> (Word -> Float) -> (Float -> Word) -> IO ()
testRaw bD fD bF fF rF = do
  print (map bD [1.5, -1.5], map fD [0x3FEFFFFFFFFFFFFF, 0xBFF7FFFFFFFFFFFF])
  print (map bF [1.5, -1.5], map fF [0x3F7FFFFF, 0xFFFFFFFF3F7FFFFF])
  print (map (rF . unsafeCoerce) [0x140400000 :: Word, 0x1C0400000])

-- A GC, when it is evaluated.
gcNow :: Int -> Int
gcNow n = unsafePerformIO (performGC >> return (n - n))

-- The argument k is used again after a GC.
again :: Int -> Int -> Int
again k n = (k + gcNow n) * 1000 + k

-- The same for the field of a constructor.
data Box = Box Int

againBox :: Box -> Int -> Int
againBox (Box k) n = (k + gcNow n) * 1000 + k

tryArith :: a -> IO (Either ArithException a)
tryArith x = try (evaluate x)

testDivs :: (Int -> Int -> Int) -> (Int -> Int -> Int) -> (Word -> Word -> Word) ->
            (Int64 -> Int64 -> Int64) -> (Int64 -> Int64 -> Int64) -> (Word64 -> Word64 -> Word64) -> IO ()
testDivs dI rI dW dI64 rI64 dW64 = do
  mapM (tryArith . uncurry dI) [(7, 2), (-7, 2), (7, -2), (7, 0), (minBound, -1), (minBound, 1)] >>= print
  mapM (tryArith . uncurry rI) [(minBound, -1), (7, -1), (-7, 2), (7, 0)] >>= print
  mapM (tryArith . uncurry dW) [(7, 2), (maxBound, 3), (7, 0)] >>= print
  mapM (tryArith . uncurry dI64) [(7, 2), (-7, 2), (7, -2), (7, 0), (minBound, -1), (minBound, 1)] >>= print
  mapM (tryArith . uncurry rI64) [(minBound, -1), (7, -1), (-7, 2), (7, 0)] >>= print
  mapM (tryArith . uncurry dW64) [(7, 2), (maxBound, 3), (7, 0)] >>= print

main :: IO ()
main = do
  -- Evaluate once before reflecting/compiling to avoid lazy thunks in the graph.
  print (foo (+ 1) 0)
  print (nfib 10)
  print (nfibLet 10)
  print (sumTree (mkTree 4))
  print (addToAll 10 [1, 2, 3])
  print (nonTailCase (Just 5) + nonTailCase Nothing)
  print (pickFun True 10 3 + pickFun False 10 3)
  print (nfibI 10)
  print (nfibO 10)
  print (nfibD dictInt 10)
  print (letSeq 3)
  print (loopSeq [1, 2, 3] 3)
  print (nfibDbl 10, sumFlt 0 10)
  print (arithDbl 3 2, arithDbl 1 2, arithFlt 3 2, arithFlt 1 2)
  print (map (uncurry cmpDbl) dblPairs, map (uncurry cmpFlt) fltPairs)
  print (nfibI64 10, arithI64 3 5, arithI64 (-3) 5, arithW64 3 5, arithW64 1 0)
  print (map (uncurry cmpI64) i64Pairs, map (uncurry cmpW64) w64Pairs)
  testDivs divInt remInt divWord divI64 remI64 divW64
  testConvs convD convF convI
  print (convI64 (-5) maxBound minBound maxBound)
  testRaw bitsD fromBitsD bitsF fromBitsF rawF
  print (plus1 2, add3 1 2 3, inc3 1, mulAdd 2 3, spinTo 100 0)
  print (useBoth inc3 nfib (* 2) 1, twice add3 inc3 4, viaPap (add3 1 2) 5)

  foo' <- compileIO foo
  nfib' <- compileIO nfib
  nfibLet' <- compileIO nfibLet
  mkTree' <- compileIO mkTree
  sumTree' <- compileIO sumTree
  addToAll' <- compileIO addToAll
  nonTailCase' <- compileIO nonTailCase
  pickFun' <- compileIO pickFun
  nfibI' <- compileIO nfibI
  nfibO' <- compileIO nfibO
  letSeq' <- compileIO letSeq
  loopSeq' <- compileIO loopSeq
  nfibDbl' <- compileIO nfibDbl
  sumFlt' <- compileIO sumFlt
  arithDbl' <- compileIO arithDbl
  arithFlt' <- compileIO arithFlt
  cmpDbl' <- compileIO cmpDbl
  cmpFlt' <- compileIO cmpFlt
  nfibI64' <- compileIO nfibI64
  arithI64' <- compileIO arithI64
  arithW64' <- compileIO arithW64
  cmpI64' <- compileIO cmpI64
  cmpW64' <- compileIO cmpW64
  divInt' <- compileIO divInt
  remInt' <- compileIO remInt
  divWord' <- compileIO divWord
  divI64' <- compileIO divI64
  remI64' <- compileIO remI64
  divW64' <- compileIO divW64
  convD' <- compileIO convD
  convF' <- compileIO convF
  convI' <- compileIO convI
  convI64' <- compileIO convI64
  bitsD' <- compileIO bitsD
  fromBitsD' <- compileIO fromBitsD
  bitsF' <- compileIO bitsF
  fromBitsF' <- compileIO fromBitsF
  rawF' <- compileIO rawF
  print (foo' (+ 1) 39)
  print (nfib' 10)
  print (nfibLet' 10)
  print (sumTree' (mkTree' 4))
  print (addToAll' 10 [1, 2, 3])
  print (nonTailCase' (Just 5) + nonTailCase' Nothing)
  print (pickFun' True 10 3 + pickFun' False 10 3)
  print (nfibI' 10)
  let nfibD' Dict = nfibO'
  print (nfibD' dictInt 10)
  print (letSeq' 3)
  print (loopSeq' [1, 2, 3] 3)
  print (nfibDbl' 10, sumFlt' 0 10)
  print (arithDbl' 3 2, arithDbl' 1 2, arithFlt' 3 2, arithFlt' 1 2)
  print (map (uncurry cmpDbl') dblPairs, map (uncurry cmpFlt') fltPairs)
  print (nfibI64' 10, arithI64' 3 5, arithI64' (-3) 5, arithW64' 3 5, arithW64' 1 0)
  print (map (uncurry cmpI64') i64Pairs, map (uncurry cmpW64') w64Pairs)
  testDivs divInt' remInt' divWord' divI64' remI64' divW64'
  testConvs convD' convF' convI'
  print (convI64' (-5) maxBound minBound maxBound)
  testRaw bitsD' fromBitsD' bitsF' fromBitsF' rawF'
  -- compile is lazy: the function is compiled when it is first used.
  let nfibP = compile nfib
      sumP  = compile sumTree
  print (nfibP 10, sumP (mkTree 3), nfibP 12)
  -- Compiling something that is not a function, or is already compiled, gives it back.
  print (compile (42 :: Int), compile "abc", compile (Just (3 :: Int)), compile nfib' 10)
  -- A section.
  print (compile plus1 2)
  -- A function that has not been run: its overloading is not resolved, so
  -- the code has redexes for it, which it evaluates.  (All the other
  -- functions here are run before they are compiled.)
  print (compile (\ x y -> x * y + 1 :: Int) 3 4)
  -- A partial application of a compiled function.
  add3' <- compileIO add3
  let add3p = compile (add3' 1 2)
  print (map (add3' 1 2) [3, 4], map add3p [3, 4])
  -- A function that uses compiled functions: it is compiled with what they
  -- were compiled from in it, except for a recursive one, which it calls.
  inc3' <- compileIO inc3
  let useBothP = useBoth inc3' nfib'
      twiceP = twice add3' inc3'
      viaPapP = viaPap add3p
  print (inc3' 1, useBothP (* 2) 1, twiceP 4, viaPapP 5)        -- run, so they are evaluated
  let useBoth' = compile useBothP
      twice' = compile twiceP
      viaPap' = compile viaPapP
  print (useBoth' (* 2) 1, twice' 4, useBoth' nfib' 7, viaPap' 5)
  -- Compiled code survives garbage collections, and so does what it refers to.
  performGC
  print (nfib' 15, sumTree' (mkTree' 6), length (addToAll' 1 [1 .. 10000]))
  performGC
  print (sum (map nfib' [1 .. 15]), loopSeq' [1 .. 100] 1000)
  -- A compiled function is serialized as its original, and compiled again when it is read.
  writeSerialized "JitCompileC.tmp" nfib'
  nfibSer <- readSerialized "JitCompileC.tmp" :: IO (Int -> Int)
  removeFile "JitCompileC.tmp"
  print (nfibSer 10)
  -- An argument that is used again after a GC.  The GC replaces the node of a
  -- small Int by an indirection to the shared one, and it does not redirect
  -- every pointer to it.
  print (again 5 0, againBox (Box 5) 0)         -- before compile, so that the arithmetic is primitives
  let again' = compile again
      againBox' = compile againBox
      seven = length "sevenss"
      eight = length "eightsss"
  print (seven + again' seven 1, [seven, again' seven 2, seven])
  print (eight + againBox' (Box eight) 1, [eight, againBox' (Box eight) 2, eight])
  -- Many compilations.
  print (sum [ compile (mulAdd k) 2 | k <- [1 .. 300 :: Int] ])
  -- A compiled loop is preempted.
  spin' <- compileIO spinTo
  tid <- forkIO (void (evaluate (spin' (-1) 0)))
  threadDelay 10000
  killThread tid
  putStrLn "preempted"

