-- The JIT compiler of the runtime, see Mhs.Compile.
-- compile gives the function itself when the runtime has no JIT compiler
-- for the machine, so the output is the same everywhere.
-- Run it with +RTS -dj -RTS to see the code.
module JitCompile(main) where
import Data.Bits
import Data.Constraint
import Data.Int(Int64)
import Data.IORef(IORef, modifyIORef, newIORef, readIORef)
import Data.Word
import Foreign.Marshal.Array
import Foreign.Ptr
import Control.Concurrent(forkIO, killThread, threadDelay)
import Control.Exception(ArithException, evaluate, try)
import Control.Monad(void)
import Mhs.Compile
import System.Directory(removeFile)
import System.IO.Serialize(writeSerialized, readSerialized)
import Primitives(IOArray, AnyType, primArrAlloc, primArrRead, primArrWrite,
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

-- Out-of-range finite values wrap mod 2^64 (matching Integer conversion);
-- NaN and +/-Inf raise ArithException Overflow.
convI :: Double -> Float -> Int
convI d f = primDoubleToInt d + primFloatToInt f * 3

convI64 :: Int -> Word -> Int64 -> Word64 -> (Int64, Word64, Int, Word)
convI64 i w l u =
  (primIntToInt64 i * 3, primWordToWord64 w * 3, primInt64ToInt l * 3, primWord64ToWord u * 3)

-- The output has to be the same on every machine.  So a value that depends
-- on the size of a word is not printed: it is compared with what the function
-- gives when it is not compiled.
testConvs :: (Int -> Word -> Int64 -> Float -> Double) -> (Int -> Word -> Int64 -> Double -> Float) ->
             (Double -> Float -> Int) -> IO ()
testConvs cD cF cI = do
  print [cD 1 2 3 0.5, cD (-1) 4000000000 (-3000000000000) 1.5]
  print [cF 1 2 3 0.5, cF (-1) 4096 (-3) 1.5]
  print [cI 1.9 2.9, cI (-1.9) (-2.9)]
  let tryI :: Int -> IO (Either ArithException Int)
      tryI = try . evaluate
      isLeft (Left _) = True
      isLeft _        = False
  ovfC <- mapM tryI [cI (0 / 0) 0, cI 0 (0 / 0), cI (1 / 0) 0, cI 0 (-(1 / 0))]
  ovfI <- mapM tryI [convI (0 / 0) 0, convI 0 (0 / 0), convI (1 / 0) 0, convI 0 (-(1 / 0))]
  print ([cD (-1) maxBound (-3) 1.5e10, cD minBound 0 minBound (-0.25)] ==
         [convD (-1) maxBound (-3) 1.5e10, convD minBound 0 minBound (-0.25)],
         [cF (-1) maxBound (-3) 1.5e10, cF minBound 0 minBound (-0.25)] ==
         [convF (-1) maxBound (-3) 1.5e10, convF minBound 0 minBound (-0.25)],
         [cI 1e30 0, cI (-1e30) 0, cI 1.5e19 0, cI (-1.5e19) 0, cI 0 1e30, cI 0 1.5e19] ==
         [convI 1e30 0, convI (-1e30) 0, convI 1.5e19 0, convI (-1.5e19) 0, convI 0 1e30, convI 0 1.5e19]
         && ovfC == ovfI && all isLeft ovfC)

testConvI64 :: (Int -> Word -> Int64 -> Word64 -> (Int64, Word64, Int, Word)) -> IO ()
testConvI64 c =
  print (c (-5) 7 (-9) 11, c (-5) maxBound minBound maxBound == convI64 (-5) maxBound minBound maxBound)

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
-- such Floats from Words with unsafeCoerce; on big-endian machines the
-- 32-bit float overlays the upper half of the Word payload, so compare
-- against the interpreted rawF rather than printing fixed little-endian bits.
rawF :: Float -> Word
rawF f = primWordFromFloatRaw f + 1

testRaw :: (Double -> Word64) -> (Word64 -> Double) -> (Float -> Word) -> (Word -> Float) -> (Float -> Word) -> IO ()
testRaw bD fD bF fF rF = do
  print (map bD [1.5, -1.5], map fD [0x3FEFFFFFFFFFFFFF, 0xBFF7FFFFFFFFFFFF])
  print (map bF [1.5, -1.5], map fF [0x3F7FFFFF, 0xFFFFFFFF3F7FFFFF])
  print (map (rF . unsafeCoerce) [0x140400000 :: Word, 0x1C0400000] ==
         map (rawF . unsafeCoerce) [0x140400000 :: Word, 0x1C0400000])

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

-- Functions that the lambda lifting takes functions out of: a lambda with
-- and without free variables, a case and a let that are not in tail
-- position, and a local loop.
mkFun :: Int -> (Int -> Int, Int -> Int)
mkFun k = (\ x -> x * k + 1, \ x -> x * 7 + 1)

lazyCase :: Maybe Int -> Int -> (Int, Int)
lazyCase m y = (case m of { Just a -> a + y; Nothing -> y * 2 }, y)

data Color = Red | Green | Blue | Black | White

lazyDefault :: Color -> Int -> (Int, Int)
lazyDefault c y = (case c of { Green -> y + 1; Black -> y + 2; _ -> y * 3 }, y)

lazyLet :: Int -> (Int -> Int, Int)
lazyLet k = (\ x -> let t = x * k in t + t, k)

sumFrom :: Int -> Int -> Int -> Int
sumFrom n = go
  where go acc i = if i > n then acc else go (acc + i) (i + 1)

applyTwice :: (Int -> Int) -> Int -> Int
applyTwice f x = f (f x)

from9 :: (Int -> Int -> Int) -> Int -> Int
from9 l acc = l acc 9

-- A case, a let, and a loop as the second argument of a seq.
seqCase :: Int -> Maybe Int -> Int
seqCase a m = a `seq` (case m of { Just b -> a + b; Nothing -> a * 2 })

seqLet :: Int -> Int -> Int
seqLet a b = a `seq` (let t = a * b in t + t)

seqLoop :: Int -> Int -> Int
seqLoop acc n = acc `seq` (let { n' = n - 1; acc' = acc + n } in if n' == 0 then acc' else seqLoop acc' n')

-- A case with a case, a let, or a seq as its scrutinee, and a case of a constructor.
ccAnd :: Int -> Int
ccAnd x = if x > 0 && x < 10 then 1 else 2

ccNest :: Int -> Int -> Int -> Int
ccNest x y z = if x > 0 && (y > 0 || z > 0) then x else y

ccNot :: Int -> Int -> Int
ccNot x y = if not (x > y) then x * 2 else y * 3

ccMaybe :: Int -> Maybe Int -> Int
ccMaybe x m = case (case m of { Nothing -> Nothing; Just y -> Just (x + y) }) of { Just z -> z * 2; Nothing -> x }

ccLet :: Int -> Int -> Int
ccLet x y = case (let t = x * y in if t > 10 then Just t else Nothing) of { Just z -> z + 1; Nothing -> x }

ccSeq :: Int -> Maybe Int -> Int
ccSeq x m = case x `seq` m of { Just z -> z + x; Nothing -> x }

-- x + y would be in two places, so this one is not converted.
ccKeep :: Int -> Int -> Int
ccKeep x y = if x > 0 && y > 0 then x * y else x + y

ccAll :: (Int -> Int) -> (Int -> Int -> Int -> Int) -> (Int -> Int -> Int) -> (Int -> Maybe Int -> Int) ->
         (Int -> Int -> Int) -> (Int -> Maybe Int -> Int) -> (Int -> Int -> Int) -> IO ()
ccAll fAnd fNest fNot fMaybe fLet fSeq fKeep = do
  print (map fAnd [0, 5, 10], [ fNest x y z | (x, y, z) <- [(0, 7, 1), (3, 7, 0), (3, 0, 1), (3, -1, 0)] ])
  print (fNot 3 4, fNot 4 3, fMaybe 3 (Just 4), fMaybe 3 Nothing, fLet 3 4, fLet 3 2, fSeq 3 (Just 4), fSeq 3 Nothing)
  print (fKeep 3 4, fKeep 0 4, fKeep 3 0)

-- Functions that are used in two places: a small one is code in both of
-- them, and a large one is a function of its own.
shSmall :: Int -> Int
shSmall x = x * 2 + 1

shLarge :: Int -> Int -> Int
shLarge x y = if x > y then (x - y) * (x + y) + x * y * 3 else (y - x) * (y + x) - x * y * 5 + 7

shBoth :: Int -> Int -> Int
shBoth a b = shSmall (shSmall a) + shLarge (shLarge a b) (shSmall b)

-- 3-way comparisons (T_ICMP, T_UCMP, T_ICMP64, T_UCMP64): case (all arms,
-- default arms, swapped literal LHS/RHS) and tail-returning compare.
cmp3Int :: Int -> Int -> Int
cmp3Int x y = case compare x y of { LT -> -1; EQ -> 0; GT -> 1 }

cmp3Word :: Word -> Word -> Int
cmp3Word x y = case compare x y of { LT -> -1; EQ -> 0; GT -> 1 }

cmp3Int64 :: Int64 -> Int64 -> Int
cmp3Int64 x y = case compare x y of { LT -> -1; EQ -> 0; GT -> 1 }

cmp3Word64 :: Word64 -> Word64 -> Int
cmp3Word64 x y = case compare x y of { LT -> -1; EQ -> 0; GT -> 1 }

cmpDefLt :: Int -> Int -> Int
cmpDefLt x y = case compare x y of { LT -> 10; _ -> 20 }

cmpDefGt :: Int -> Int -> Int
cmpDefGt x y = case compare x y of { GT -> 10; _ -> 20 }

cmpDefEq :: Int -> Int -> Int
cmpDefEq x y = case compare x y of { EQ -> 10; _ -> 20 }

cmpLitLhsInt :: Int -> Int
cmpLitLhsInt x = case compare (-1 :: Int) x of { LT -> -1; EQ -> 0; GT -> 1 }

cmpLitRhsInt :: Int -> Int
cmpLitRhsInt x = case compare x (-1 :: Int) of { LT -> -1; EQ -> 0; GT -> 1 }

cmpLitLhsWord :: Word -> Int
cmpLitLhsWord x = case compare (maxBound :: Word) x of { LT -> -1; EQ -> 0; GT -> 1 }

cmpLitRhsWord :: Word -> Int
cmpLitRhsWord x = case compare x (maxBound :: Word) of { LT -> -1; EQ -> 0; GT -> 1 }

cmpTailInt :: Int -> Int -> Ordering
cmpTailInt x y = x `seq` compare x y

cmpTailWord :: Word -> Word -> Ordering
cmpTailWord x y = x `seq` compare x y

cmpTailInt64 :: Int64 -> Int64 -> Ordering
cmpTailInt64 x y = x `seq` compare x y

cmpTailWord64 :: Word64 -> Word64 -> Ordering
cmpTailWord64 x y = x `seq` compare x y

testOrdCmp :: IO ()
testOrdCmp = do
  let is  = [minBound, minBound + 1, -4096, -4095, -2, -1, 0, 1, 4095, 4096, maxBound - 1, maxBound] :: [Int]
      ws  = [0, 1, 2, 4095, 4096, maxBound - 4096, maxBound - 4095, maxBound - 2, maxBound - 1, maxBound] :: [Word]
      i64 = [minBound, minBound + 1, -4096, -1, 0, 1, 4095, maxBound - 1, maxBound] :: [Int64]
      w64 = [0, 1, 4095, 4096, maxBound - 4095, maxBound - 1, maxBound] :: [Word64]
  -- Evaluate once before compile so Ord dictionaries resolve to primitives.
  _ <- evaluate (cmp3Int 0 1 + cmp3Word 0 1 + cmp3Int64 0 1 + cmp3Word64 0 1
                 + cmpDefLt 0 1 + cmpDefGt 0 1 + cmpDefEq 0 1
                 + cmpLitLhsInt 0 + cmpLitRhsInt 0 + cmpLitLhsWord 0 + cmpLitRhsWord 0)
  _ <- evaluate (cmpTailInt 0 1 == LT && cmpTailWord 0 1 == LT && cmpTailInt64 0 1 == LT && cmpTailWord64 0 1 == LT)
  let c3I   = compile cmp3Int
      c3W   = compile cmp3Word
      c3I64 = compile cmp3Int64
      c3W64 = compile cmp3Word64
      cDLt  = compile cmpDefLt
      cDGt  = compile cmpDefGt
      cDEq  = compile cmpDefEq
      cLLI  = compile cmpLitLhsInt
      cLRI  = compile cmpLitRhsInt
      cLLW  = compile cmpLitLhsWord
      cLRW  = compile cmpLitRhsWord
      cTI   = compile cmpTailInt
      cTW   = compile cmpTailWord
      cTI64 = compile cmpTailInt64
      cTW64 = compile cmpTailWord64
  print ( [ c3I x y   | x <- is,  y <- is  ] == [ cmp3Int x y   | x <- is,  y <- is  ]
        , [ c3W x y   | x <- ws,  y <- ws  ] == [ cmp3Word x y  | x <- ws,  y <- ws  ]
        , [ c3I64 x y | x <- i64, y <- i64 ] == [ cmp3Int64 x y | x <- i64, y <- i64 ]
        , [ c3W64 x y | x <- w64, y <- w64 ] == [ cmp3Word64 x y | x <- w64, y <- w64 ]
        )
  print ( [ (cDLt x y, cDGt x y, cDEq x y) | x <- is, y <- is ]
       == [ (cmpDefLt x y, cmpDefGt x y, cmpDefEq x y) | x <- is, y <- is ]
        , map cLLI is == map cmpLitLhsInt is
        , map cLRI is == map cmpLitRhsInt is
        , map cLLW ws == map cmpLitLhsWord ws
        , map cLRW ws == map cmpLitRhsWord ws
        )
  print ( [ cTI x y   | x <- is,  y <- is  ] == [ cmpTailInt x y   | x <- is,  y <- is  ]
        , [ cTW x y   | x <- ws,  y <- ws  ] == [ cmpTailWord x y  | x <- ws,  y <- ws  ]
        , [ cTI64 x y | x <- i64, y <- i64 ] == [ cmpTailInt64 x y | x <- i64, y <- i64 ]
        , [ cTW64 x y | x <- w64, y <- w64 ] == [ cmpTailWord64 x y | x <- w64, y <- w64 ]
        )

-- Join point used from multiple arms at different depths (0, 1, 2 fields),
-- and never evaluated on the fast path.
joinMulti :: Maybe (Int, Int) -> Int -> Int
joinMulti mx y =
  let fallback = y * 10 + 7
  in case mx of
       Nothing -> fallback
       Just p -> case p of
         (a, b) -> if a + b > 10 then a * b else fallback

-- Nested join points: inner join point jumps to outer join point.
joinNested :: Maybe Int -> Maybe Int -> Int -> Int
joinNested mx my z =
  let outer = z + 100
      inner = case my of
        Nothing -> outer
        Just b  -> if b == 0 then outer else b + z
  in case mx of
       Nothing -> outer
       Just a  -> if a > 0 then a * 2 else inner

-- Join point containing a tail self-call inside a loop.
joinLoop :: Int -> [Int] -> Int
joinLoop acc xs =
  let step = case xs of { [] -> acc; _:ys -> joinLoop (acc + 1) ys }
  in case xs of
       [] -> acc
       y:_ -> if y < 0 then acc else step

-- (seq a f) b commutes to seq a (f b) while preserving strictness of a.
seqApp :: Int -> Int -> Int
seqApp x y = (x `seq` (+ 1)) y

-- let x = e in seq x x simplifies to e.
letSeqSelf :: Int -> Int
letSeqSelf x = let y = x * 3 + 1 in y `seq` y

testJoinAndSeq :: IO ()
testJoinAndSeq = do
  let jCases = [(Nothing, 5), (Just (2, 3), 5), (Just (4, 9), 5)]
      nCases = [(Nothing, Nothing, 3), (Just 5, Nothing, 3), (Just 0, Nothing, 3), (Just 0, Just 0, 3), (Just 0, Just 7, 3)]
  _ <- evaluate (joinMulti Nothing 1 + joinNested Nothing Nothing 1 + joinLoop 0 [1, 2] + seqApp 1 2 + letSeqSelf 1)
  let cJM  = compile joinMulti
      cJN  = compile joinNested
      cJL  = compile joinLoop
      cSA  = compile seqApp
      cLSS = compile letSeqSelf
  print ( [ cJM m y | (m, y) <- jCases ] == [ joinMulti m y | (m, y) <- jCases ]
        , [ cJN mx my z | (mx, my, z) <- nCases ] == [ joinNested mx my z | (mx, my, z) <- nCases ]
        , cJL 0 [1, 2, 3, -1, 4] == joinLoop 0 [1, 2, 3, -1, 4]
        , cJL 0 [1 .. 100] == joinLoop 0 [1 .. 100]
        , cSA 10 20 == 21
        , cLSS 7 == 22
        )
  -- Verify join point is not evaluated on the fast path, and seqApp stays strict in x.
  print (cJM (Just (5, 6)) (error "unused join"))
  r <- try (evaluate (cSA (1 `quot` 0) 20)) :: IO (Either ArithException Int)
  print r

-- Strict constructor wrapper beta-reduction (nested + tail + strictness order).
data SBin = SBin !Int !Int Int !SBin | STip deriving (Eq, Show)

sBinSum :: SBin -> Int
sBinSum STip = 0
sBinSum (SBin a b c r) = a + b + c + sBinSum r

buildSBin :: Int -> Int -> SBin
buildSBin 0 _ = STip
buildSBin n k =
  let r = buildSBin (n - 1) k
  in case r of
       STip -> SBin 1 k (n * 10) STip
       SBin s _ _ _ ->
         if even s
           then SBin (s + 1) (k + n) (n * 10) r
           else SBin (s + 2) (k + n) (n * 10) (SBin (s + 1) k (n * 5) r)

strictConOrder :: Int -> Int -> Int -> SBin
strictConOrder a b c = SBin a b c STip

-- Join point whose RHS starts with a let must not float the inner let out
-- onto the fast path, and seq on a strict constructor preserves strictness.
joinLetRHS :: Maybe (Int, Int) -> Int -> Int
joinLetRHS m y =
  let j = let z = y * 3 + 1 in z + z
  in case m of
       Just (x, w) -> if x > 0 then x + w else j
       Nothing     -> j

seqStrictCon :: Int -> Int -> Int
seqStrictCon a b = SBin a b (error "lazy") STip `seq` (a + b)

testStrictCon :: IO ()
testStrictCon = do
  _ <- evaluate (sBinSum (buildSBin 3 1))
  _ <- evaluate (strictConOrder 1 2 3)
  _ <- evaluate (joinLetRHS Nothing 1 + seqStrictCon 1 2)
  let cBuild = compile buildSBin
      cOrd   = compile strictConOrder
      cJLR   = compile joinLetRHS
      cSSC   = compile seqStrictCon
  print ( cBuild 8 5 == buildSBin 8 5
        , sBinSum (cBuild 10 3) == sBinSum (buildSBin 10 3)
        , cJLR (Just (40, 2)) (error "unused join let") == 42
        , cJLR (Just (0, 2)) 5 == 32 && cJLR Nothing 5 == 32
        , cSSC 10 20 == 30
        )
  -- Lazy 3rd field is not forced; strict 1st field is forced before 2nd.
  case cOrd 1 2 (error "lazy field") of
    SBin a b _ _ -> print (a, b)
    STip         -> print (0 :: Int, 0 :: Int)
  r <- try (evaluate (cOrd (1 `quot` 0) (error "second") 3)) :: IO (Either ArithException SBin)
  print r
  r2 <- try (evaluate (cSSC (1 `quot` 0) 2)) :: IO (Either ArithException Int)
  print r2

-- A let-bound thunk outside a recursive loop referenced once syntactically
-- inside the loop must remain shared (and lazy) after JIT compilation.
shareLoop :: IORef Int -> Int -> Int -> Int
shareLoop ref x n = go n
  where
    shared = unsafePerformIO (modifyIORef ref (+ 1) >> return (x + 1))
    go 0 = 0
    go k = shared + go (k - 1)

testShareLoop :: (IORef Int -> Int -> Int -> Int) -> IO (Int, Int, Int, Int)
testShareLoop f = do
  r0 <- newIORef 0
  let s0 = f r0 10 0
  c0 <- s0 `seq` readIORef r0
  r1 <- newIORef 0
  let s1 = f r1 10 50
  c1 <- s1 `seq` readIORef r1
  return (s0, c0, s1, c1)

tryArith :: a -> IO (Either ArithException a)
tryArith x = try (evaluate x)

bitOpsInt :: Int -> (Int, Int, Int)
bitOpsInt x = (countLeadingZeros x, countTrailingZeros x, popCount x)

bitOpsWord :: Word -> (Int, Int, Int)
bitOpsWord x = (countLeadingZeros x, countTrailingZeros x, popCount x)

bitOpsI64 :: Int64 -> (Int, Int, Int)
bitOpsI64 x = (countLeadingZeros x, countTrailingZeros x, popCount x)

bitOpsW64 :: Word64 -> (Int, Int, Int)
bitOpsW64 x = (countLeadingZeros x, countTrailingZeros x, popCount x)

testBitOps :: IO ()
testBitOps = do
  let is  = [0, 1, 2, 3, -1, minBound, maxBound, 0x100, 0x55555555] :: [Int]
      ws  = [0, 1, 2, 3, maxBound, 0x80000000, 0x100, 0xaaaaaaaa] :: [Word]
      i64 = [0, 1, 2, -1, minBound, maxBound, 0x0123456789abcdef, 0x0010000000000000] :: [Int64]
      w64 = [0, 1, 2, maxBound, 0x8000000000000000, 0xfedcba9876543210, 0x0000000100000000] :: [Word64]
  _ <- evaluate (bitOpsInt 1 `seq` bitOpsWord 1 `seq` bitOpsI64 1 `seq` bitOpsW64 1)
  let cI   = compile bitOpsInt
      cW   = compile bitOpsWord
      cI64 = compile bitOpsI64
      cW64 = compile bitOpsW64
  print ( map cI is == map bitOpsInt is
        , map cW ws == map bitOpsWord ws
        , map cI64 i64 == map bitOpsI64 i64
        , map cW64 w64 == map bitOpsW64 w64
        )
  print (cI64 0, cI64 (-1), cI64 0x0123456789abcdef, cW64 0x0000000100000000)

-- Commuting (case s of ...) arg, nested case elimination on a known scrutinee,
-- and open-coded A.read / A.write (including extra continuation args and GC).
data ArrWrap a = ArrWrap Int Int (IOArray a)

nestedCase :: ArrWrap Int -> Int -> Int
nestedCase w x =
  let a = case w of ArrWrap lo _ _ -> lo
      b = case w of ArrWrap _ hi _ -> hi
      f = case w of ArrWrap lo hi _ -> \y -> lo + hi + y
  in a + b + f x

arrReadStrict :: ArrWrap Int -> Int -> IO Int
arrReadStrict (ArrWrap _ _ a) i = do
  v <- primArrRead a i
  return $! v

arrLoop :: ArrWrap Int -> Int -> Int -> IO Int
arrLoop w n acc =
  if n < 0 then return acc
  else do
    x <- arrReadStrict w n
    case w of
      ArrWrap _ _ a -> primArrWrite a n (x + n)
    y <- case w of
      ArrWrap _ _ a -> primArrRead a n
    arrLoop w (n - 1) (acc + y)

arrWriteLazy :: IOArray Int -> Int -> IO Int
arrWriteLazy a n = do
  -- Store a thunk (not evaluated by A.write), trigger GC while writing, then read back.
  primArrWrite a 0 (error "lazy arr elem")
  primArrWrite a 1 (gcNow n + 40)
  primArrWrite a (gcNow n + 2) (n + 2)
  x <- primArrRead a 1
  y <- primArrRead a 2
  return (x + y)

testArrAndCase :: IO ()
testArrAndCase = do
  a1 <- primArrAlloc 8 (1 :: Int)
  a2 <- primArrAlloc 8 (1 :: Int)
  let w1 = ArrWrap 3 7 a1
      w2 = ArrWrap 3 7 a2
  _ <- evaluate (nestedCase w1 5)
  _ <- arrLoop w1 0 0
  _ <- arrWriteLazy a1 1
  a1' <- primArrAlloc 8 (1 :: Int)
  a2' <- primArrAlloc 8 (1 :: Int)
  let w1' = ArrWrap 3 7 a1'
      w2' = ArrWrap 3 7 a2'
      cNC = compile nestedCase
      cLoop = compile arrLoop
      cLazy = compile arrWriteLazy
  rI <- arrLoop w1' 7 0
  rC <- cLoop w2' 7 0
  lI <- arrWriteLazy a1' 10
  lC <- cLazy a2' 10
  print (cNC w1' 5 == nestedCase w1' 5, cNC w1' 5, rI == rC, rC, lI == lC, lC)

testDivs :: (Int -> Int -> Int) -> (Int -> Int -> Int) -> (Word -> Word -> Word) ->
            (Int64 -> Int64 -> Int64) -> (Int64 -> Int64 -> Int64) -> (Word64 -> Word64 -> Word64) -> IO ()
testDivs dI rI dW dI64 rI64 dW64 = do
  mapM (tryArith . uncurry dI) [(7, 2), (-7, 2), (7, -2), (7, 0), (minBound, -1), (minBound, 1)] >>= print
  mapM (tryArith . uncurry rI) [(minBound, -1), (7, -1), (-7, 2), (7, 0)] >>= print
  mapM (tryArith . uncurry dW) [(7, 2), (7, 0)] >>= print
  print (dW maxBound 3 == divWord maxBound 3)   -- depends on the size of a word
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
  testConvI64 convI64
  testRaw bitsD fromBitsD bitsF fromBitsF rawF
  print (plus1 2, add3 1 2 3, inc3 1, mulAdd 2 3, spinTo 100 0)
  print (useBoth inc3 nfib (* 2) 1, twice add3 inc3 4, viaPap (add3 1 2) 5)
  print (fst (mkFun 3) 4, snd (mkFun 3) 4, lazyCase (Just 1) 2, lazyCase Nothing 2, sumFrom 10 0 1)
  print (lazyDefault Green 1, lazyDefault Black 1, lazyDefault Blue 2, fst (lazyLet 3) 4, applyTwice (+ 1) 1, from9 (+) 1)
  print (seqCase 3 (Just 4), seqCase 3 Nothing, seqLet 3 4, seqLoop 0 10)
  ccAll ccAnd ccNest ccNot ccMaybe ccLet ccSeq ccKeep
  print (shBoth 3 4, shBoth 4 3, shBoth (-5) 2)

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
  testConvI64 convI64'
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
  writeSerialized "JitCompile.tmp" nfib'
  nfibSer <- readSerialized "JitCompile.tmp" :: IO (Int -> Int)
  removeFile "JitCompile.tmp"
  print (nfibSer 10)
  -- A function that the lambda lifting made is not a node of the original,
  -- and is serialized as a graph that is made for it.  Here: two lambdas,
  -- cases that are not evaluated yet, a lambda with a let, and a local loop.
  let mkFun' = compile mkFun
      lazyCase' = compile lazyCase
      lazyDefault' = compile lazyDefault
      lazyLet' = compile lazyLet
      sumFrom' = compile sumFrom
      lam = fst (mkFun' 3)
      lam0 = snd (mkFun' 3)
      cas = (lazyCase' (Just 1) 2, lazyCase' Nothing 2)
      def = (lazyDefault' Green 1, lazyDefault' Black 1, lazyDefault' Blue 2)
      lamLet = fst (lazyLet' 3)
      loop = sumFrom' 10
      whnf3 (a, b, c) = a `seq` b `seq` c
  lam `seq` lam0 `seq` fst cas `seq` snd cas `seq` whnf3 def `seq` lamLet `seq` loop `seq` return ()
  writeSerialized "JitCompile.tmp" ((lam, lam0), cas, def, lamLet, loop)
  ((lamS, lam0S), casS, defS, lamLetS, loopS) <- readSerialized "JitCompile.tmp"
    :: IO ((Int -> Int, Int -> Int), ((Int, Int), (Int, Int)), ((Int, Int), (Int, Int), (Int, Int)), Int -> Int, Int -> Int -> Int)
  removeFile "JitCompile.tmp"
  print (lamS 4, lam0S 4, casS, defS, lamLetS 4, loopS 0 1)
  print (lam 4, lam0 4, cas, def, lamLet 4, loop 0 1)
  -- A function that uses lifted functions.  It has the code of the one
  -- without free variables in it.  A closure of one with free variables is
  -- a partial application of code, which is a value, and is called.
  let twiceLam = applyTwice lam
      twiceLam0 = applyTwice lam0
      twiceLoop = applyTwice (from9 loop)
  print (twiceLam 5, twiceLam0 5, twiceLoop 7)  -- run, so they are evaluated
  print (compile twiceLam 5, compile twiceLam0 5, compile twiceLoop 7)
  -- The second argument of a seq is in tail position: a case, a let, or a
  -- loop there is code of the function, and not a function of its own.
  print (compile seqCase 3 (Just 4), compile seqCase 3 Nothing, compile seqLet 3 4, compile seqLoop 0 10)
  -- The commuting conversion: the inner case, let, or seq is code of the
  -- function too, where no alternative but an atom gets to be in two places.
  ccAll (compile ccAnd) (compile ccNest) (compile ccNot) (compile ccMaybe) (compile ccLet) (compile ccSeq) (compile ccKeep)
  -- A node that is used in two places: it is code in both if it is small.
  let shBoth' = compile shBoth
  print (shBoth' 3 4, shBoth' 4 3, shBoth' (-5) 2)
  -- A thunk outside a recursive loop stays shared (and lazy) across iterations.
  testShareLoop shareLoop >>= print
  shareLoop' <- compileIO shareLoop
  testShareLoop shareLoop' >>= print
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
  -- 3-way Ordering comparisons (T_ICMP, T_UCMP, T_ICMP64, T_UCMP64).
  testOrdCmp
  -- Join points (tail-only let), nested join points, self-loop join points,
  -- and seq commuting/simplification.
  testJoinAndSeq
  -- Strict constructor wrapper beta-reduction and strictness ordering.
  testStrictCon
  -- Bit-counting primops (T_CLZ, T_CTZ, T_POPCOUNT, and 64-bit variants).
  testBitOps
  -- Commuted case/app, nested case elimination, and open-coded A.read/A.write.
  testArrAndCase
  -- A compiled loop is preempted.
  spin' <- compileIO spinTo
  tid <- forkIO (void (evaluate (spin' (-1) 0)))
  threadDelay 10000
  killThread tid
  putStrLn "preempted"

