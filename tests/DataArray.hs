module DataArray(main) where
import Control.Monad(when)
import Control.Monad.ST
import Data.Array
import Data.Array.IO
import Data.Array.ST
import Data.Array.Unboxed(UArray)
import qualified Data.Array.Unboxed as U

sieve :: Int -> UArray Int Bool
sieve n = runSTUArray $ do
  a <- newArray (2, n) True
  let cross p = mapM_ (\ i -> writeArray a i False) [p*p, p*p+p .. n]
  mapM_ (\ p -> readArray a p >>= \ b -> when b (cross p)) (takeWhile (\ p -> p*p <= n) [2..])
  return a

main :: IO ()
main = do
  let a = listArray ((0,0),(1,2)) "abcdef"
  print (a ! (1,0), bounds a)
  print (a // [((0,1),'x')])
  print [ i | (i, True) <- U.assocs (sieve 30) ]
  m <- newListArray (0, 4) [3,1,4,1,5] :: IO (IOUArray Int Int)
  readArray m 2 >>= writeArray m 0
  getElems m >>= print
  f <- freeze m :: IO (Array Int Int)
  print (sum f)
  print (runST (do { s <- newArray (1, 3) 'z' :: ST s (STArray s Int Char); writeArray s 2 'y'; getElems s }))
