module JitCompile(main) where
import Data.Bits
import Data.Word
import Foreign.Marshal.Array
import Foreign.Ptr
import Mhs.Compile
import Primitives(IOArray, AnyType, primArrAlloc)
import System.Mem(performGC)
import Unsafe.Coerce(unsafeCoerce)

foo :: (Int -> Int) -> Int -> Int
foo f x = f (f (f x))

nfib :: Int -> Int
nfib n = if n < 2 then 1 else nfib (n - 1) + nfib (n - 2) + 1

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
addToAll k xs = map (\ x -> k + x) xs

nonTailCase :: Maybe Int -> Int
nonTailCase mx = 10 + case mx of
  Nothing -> 0
  Just x  -> x * 2

pickFun :: Bool -> Int -> Int -> Int
pickFun b x = case b of
  True  -> \ y -> x + y
  False -> \ y -> x - y

movImm64 :: Word8 -> Word64 -> [Word32]
movImm64 reg w =
  [ 0xD2800000 .|. (fromIntegral ((w `shiftR`  0) .&. 0xFFFF) `shiftL` 5) .|. r
  , 0xF2A00000 .|. (fromIntegral ((w `shiftR` 16) .&. 0xFFFF) `shiftL` 5) .|. r
  , 0xF2C00000 .|. (fromIntegral ((w `shiftR` 32) .&. 0xFFFF) `shiftL` 5) .|. r
  , 0xF2E00000 .|. (fromIntegral ((w `shiftR` 48) .&. 0xFFFF) `shiftL` 5) .|. r
  ]
  where r = fromIntegral reg

main :: IO ()
main = do
  mjh <- getJitHelpers
  putStrLn $ "hasJit: " ++ show (case mjh of Just _ -> True; Nothing -> False)

  -- Evaluate once before reflecting/compiling to avoid lazy thunks in the graph.
  print (foo (+ 1) 0)
  print (nfib 10)
  print (nfibLet 10)
  print (sumTree (mkTree 4))
  print (addToAll 10 [1, 2, 3])
  print (nonTailCase (Just 5) + nonTailCase Nothing)
  print (pickFun True 10 3 + pickFun False 10 3)

  foo' <- compile foo
  nfib' <- compile nfib
  nfibLet' <- compile nfibLet
  mkTree' <- compile mkTree
  sumTree' <- compile sumTree
  addToAll' <- compile addToAll
  nonTailCase' <- compile nonTailCase
  pickFun' <- compile pickFun
  print (foo' (+ 1) 39)
  print (nfib' 10)
  print (nfibLet' 10)
  print (sumTree' (mkTree' 4))
  print (addToAll' 10 [1, 2, 3])
  print (nonTailCase' (Just 5) + nonTailCase' Nothing)
  print (pickFun' True 10 3 + pickFun' False 10 3)

  v <- compile (42 :: Int)
  print v
  case mjh of
    Nothing -> putStrLn "no helpers"
    Just jh -> do
      let thunk :: Int
          thunk = sum [1 .. 10] + 68  -- 55 + 68 = 123
      refs <- primArrAlloc 1 (unsafeCoerce thunk :: AnyType) :: IO (IOArray AnyType)
      let insns :: [Word32]
          insns =
            [ 0xF9401420  -- ldr x0, [x1, #40] (jd_refs[0])
            ]
            ++ movImm64 2 (fromIntegral (ptrToWordPtr (jhEvalaTop jh)))
            ++ [ 0xD61F0040 ] -- br x2
      jitVal <- withArray insns $ \p ->
        mkJit p (length insns * 4) 0 refs :: IO Int
      performGC
      print jitVal
      performGC
      putStrLn "done"
