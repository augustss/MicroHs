-- The arguments of a JavaScript import are $1, $2, ...: $01 is another variable.
module JSBadParam(main) where

foreign import javascript unsafe "$01 + 1" inc :: Int -> Int

main :: IO ()
main = print (inc 1)
