module JSVal(main) where
import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.IORef
import Data.List(isInfixOf)
import Foreign.C.Types(CInt)
import Foreign.Ptr
import GHC.Wasm.Prim
import System.Directory(removeFile)
import System.IO
import System.IO.Serialize(hSerialize)
import System.Mem(performGC)

foreign import javascript unsafe "$1 + $2"                     add        :: Int -> Int -> Int
foreign import javascript unsafe "return $1 * $2;"             mul        :: Double -> Double -> Double
foreign import javascript unsafe "$1 > 3"                      gt3        :: Int -> Bool
foreign import javascript unsafe "$1 ? 'yes' : 'no'"           boolStr    :: Bool -> JSString
foreign import javascript unsafe "String.fromCodePoint($1)"    charStr    :: Char -> JSString
foreign import javascript unsafe "$1.codePointAt(0)"           firstChar  :: JSString -> Char
foreign import javascript unsafe "String($1)"                  wordStr    :: Word -> JSString
foreign import javascript unsafe "({ a: $1, b: $2 })"          mkObj      :: Int -> JSString -> IO JSVal
foreign import javascript unsafe "$1[$2]"                      getProp    :: JSVal -> JSString -> IO JSVal
foreign import javascript unsafe "$1[$2] = $3"                 setProp    :: JSVal -> JSString -> JSVal -> IO ()
foreign import javascript unsafe "JSON.stringify($1)"          stringify  :: JSVal -> IO JSString
foreign import javascript unsafe "typeof $1"                   typeOf     :: JSVal -> IO JSString
foreign import javascript unsafe "$1"                          intToJSVal :: Int -> IO JSVal
foreign import javascript unsafe "$1"                          jsValToInt :: JSVal -> IO Int
foreign import javascript unsafe "$1"                          strToJSVal :: JSString -> IO JSVal
foreign import javascript unsafe "[1,2,3].map($1)"             mapJS      :: JSVal -> IO JSVal
foreign import javascript unsafe "$1()"                        call0      :: JSVal -> IO JSVal
foreign import javascript unsafe "$1($2, $3)"                  call2      :: JSVal -> JSVal -> JSVal -> IO JSVal
foreign import javascript unsafe "Promise.resolve().then($1)"  later      :: JSVal -> IO ()
foreign import javascript unsafe "$1.then($2)"                 thenP      :: JSVal -> JSVal -> IO ()
foreign import javascript unsafe "mhsjs.kv.size"               tableSize  :: IO Int
foreign import javascript unsafe "globalThis"                  global     :: JSVal
foreign import javascript unsafe "typeof globalThis.mhsjs_free_test"
                                                        freeTest   :: IO JSString
foreign import javascript safe "$1.no.such"             badProp    :: JSVal -> IO JSVal
foreign import javascript safe "throw new Error('\955 boom')" throwUni :: IO ()
foreign import javascript interruptible "await $1"      await      :: JSVal -> IO JSVal
foreign import javascript interruptible "$1"            idPtr      :: Ptr a -> IO (Ptr a)
-- As in GHC's WebAssembly backend, an import without a safety annotation, and a
-- safe one, are asynchronous, like an interruptible one.
foreign import javascript "return await $1"             awaitDefault :: JSVal -> IO JSVal
foreign import javascript safe "await new Promise(r => setTimeout(r, 1)); return $1 + 1"
                                                        safeLater  :: Int -> IO Int
foreign import javascript "throw new Error('default boom')" throwDefault :: IO ()
-- The newtypes for C types work in an asynchronous import as in a synchronous one.
foreign import javascript unsafe "$1 + 1" cintNow :: CInt -> IO CInt
foreign import javascript safe "$1 + 1" cintLater :: CInt -> IO CInt
-- A result that JavaScript cannot convert to the type of the import.
foreign import javascript safe "1n" bigInt :: IO Int
-- An exception that JavaScript cannot convert to a string.
foreign import javascript safe "throw Object.create(null)" throwBare :: IO ()
foreign import javascript unsafe "new Promise(function (r) { Promise.resolve().then(function () { r($1) }) })"
                                                        delayed    :: Int -> IO JSVal
foreign import javascript unsafe "Promise.reject(new Error('nope'))"
                                                        rejected   :: IO JSVal
-- Multi-line code with a comment
foreign import javascript unsafe "// a comment\n\
                          \ var s = 0;\n\
                          \ for (var i = 1; i <= $1; i++) s += i;\n\
                          \ return s; // done"
                                                        sumTo      :: Int -> Int
-- A regular expression literal is skipped like a string: the ' in it starts no
-- string, so the ; and the return after it are seen, and the code is statements.
foreign import javascript unsafe "globalThis.mhsRe = $1.replace(/'/g, ''); return globalThis.mhsRe.length"
                                                        dropQuotes :: JSString -> Int
-- A / after a value is a division, so it does not hide the ; and the return.
foreign import javascript unsafe "globalThis.mhsQ = ($1) / 2; return globalThis.mhsQ / 2"
                                                        quarter    :: Int -> Int

-- What the compiler wraps an asynchronous import in (MicroHs.Desugar.jsAwait):
-- the kind of the result (0 = JSVal) and the Promise give (error flag, result).
jsawait :: Int -> JSVal -> IO (Int, JSVal)
jsawait = _primitive "IO.jsawait"

main :: IO ()
main = do
  print (add 3 4)
  print (mul 3 4)
  print (gt3 2, gt3 5)
  print (fromJSString (boolStr True), fromJSString (boolStr False))
  print (fromJSString (charStr 'x'), fromJSString (charStr '\955'))
  print (firstChar (toJSString "abc"), firstChar (toJSString "\955"))
  print (sumTo 100)
  print (dropQuotes (toJSString "it's 'q'"), quarter 8)
  print (fromJSString (wordStr 4000000000))   -- a Word >= 2^31 must not arrive negative

  o <- mkObj 42 (toJSString "hello, \955 world")
  stringify o >>= putStrLn . fromJSString
  a <- getProp o (toJSString "a")
  jsValToInt a >>= print
  typeOf a >>= print . fromJSString
  typeOf o >>= print . fromJSString
  n <- getProp o (toJSString "nothing")
  print (isUndefined n, isNull n, isUndefined a, isNull jsNull)
  setProp o (toJSString "b") jsNull
  stringify o >>= print . fromJSString
  print (fromJSString (toJSString "abc") == "abc", fromJSString (toJSString "abc") == "abd")
  print (fromJSString (toJSString ('\xFEFF' : "bom")) == '\xFEFF' : "bom")   -- a leading byte order mark survives
  print (textFromJSString (textToJSString "text \955"))
  print (textFromJSString (textToJSString "nul\0byte"))
  idPtr (nullPtr `plusPtr` 12) >>= \ p -> print (p == nullPtr `plusPtr` 12)

  -- synchronous callbacks
  dbl <- syncCallback1' $ \ v -> do
    i <- jsValToInt v
    intToJSVal (i * 2)
  mapJS dbl >>= stringify >>= print . fromJSString
  r <- newIORef (0::Int)
  cnt <- syncCallback2 $ \ x y -> do
    i <- jsValToInt x
    j <- jsValToInt y
    modifyIORef r (+ (i + j))
  vx <- intToJSVal 10
  vy <- intToJSVal 5
  replicateM_ 3 $ call2 cnt vx vy
  readIORef r >>= print
  -- a callback that calls back into JavaScript, which calls back into Haskell
  nest <- syncCallback' $ do
    v <- mapJS dbl
    stringify v >>= putStrLn . ("nested: " ++) . fromJSString
    strToJSVal (toJSString "nested done")
  call0 nest >>= stringify >>= print . fromJSString

  -- handles are dropped when JSVals are garbage collected
  s0 <- tableSize
  forM_ [1..1000::Int] $ \ i -> mkObj i (toJSString "x")
  performGC
  s1 <- tableSize
  putStrLn $ if s1 < s0 + 1000 then "GC frees handles" else "GC did not free handles " ++ show (s0, s1)
  freeJSVal o
  freeJSVal dbl

  -- JavaScript exceptions with safe (asynchronous) imports
  r1 <- try (badProp n)
  case r1 of
    Left e@(JSException _) -> putStrLn $ "caught " ++ (if "TypeError" `isInfixOf` show e then "TypeError" else show e)
    Right _ -> putStrLn "no exception"
  -- the exception value survives a handler of the wrong type
  r1' <- try (try @IOException (badProp n))
  case r1' of
    Left e@(JSException _) -> putStrLn $ "rethrown " ++ (if "TypeError" `isInfixOf` show e then "TypeError" else show e)
    Right _ -> putStrLn "no exception"
  -- the message of a JavaScript exception is decoded as UTF-8
  r1u <- try throwUni
  putStrLn $ either (\ e -> if "\955 boom" `isInfixOf` show (e :: JSException) then "unicode message: ok" else show e) (const "no exception") r1u
  -- interruptible imports wait for a Promise
  v <- await =<< delayed 42
  jsValToInt v >>= print
  r2 <- try (await =<< rejected)
  case r2 of
    Left e@(JSException _) -> putStrLn $ "caught " ++ (if "nope" `isInfixOf` show e then "nope" else show e)
    Right _ -> putStrLn "no exception"
  -- so do safe imports, and imports without a safety annotation
  delayed 43 >>= awaitDefault >>= jsValToInt >>= print
  safeLater 44 >>= print
  r3 <- try throwDefault
  putStrLn $ either (\ e -> if "default boom" `isInfixOf` show (e :: JSException) then "caught default boom" else show e) (const "no exception") r3

  cintNow 46 >>= cintLater >>= print

  -- a result that cannot be converted is an exception for the thread that waits for it
  r5 <- try bigInt
  putStrLn $ either (\ e -> if "TypeError" `isInfixOf` show (e :: JSException) then "caught TypeError (BigInt)" else show e) (("no exception: " ++) . show) r5

  -- showing an exception that has no toString is not fatal
  r4 <- try throwBare
  putStrLn $ either (\ e -> "caught " ++ displayException (e :: JSException)) (const "no exception") r4

  -- a JSVal cannot be serialized: an exception, as for any other foreign pointer
  one <- intToJSVal 1
  rs <- try (withFile "JSVal.tmp" WriteMode $ \ h -> hSerialize h one)
  putStrLn $ either (\ e -> "serialize: " ++ show (e :: SomeException)) (const "serialize: no exception") rs
  removeFile "JSVal.tmp"

  -- the primitive behind the asynchronous imports is an ordinary IO action:
  -- running it again waits for the Promise again
  p46 <- delayed 46
  let aw = jsawait 0 p46
  (_, a1) <- aw
  (_, a2) <- aw
  jsValToInt a1 >>= print
  jsValToInt a2 >>= print

  -- asynchronous callbacks run after main has finished
  done <- syncCallback1 $ \ _ -> putStrLn "promise resolved"
  acb <- asyncCallback $ putStrLn "async callback called"
  later acb
  p <- call0 acb
  thenP p done
  -- threads keep running after main: a thread woken by a callback runs right
  -- after the callback, and a thread in threadDelay is resumed by a timer
  mv <- newEmptyMVar
  _ <- forkIO $ takeMVar mv >>= \ s -> putStrLn ("woken " ++ s)
  wake <- syncCallback $ putMVar mv "by callback"
  later wake
  _ <- forkIO $ threadDelay 20000 >> putStrLn "timer thread ran"
  putStrLn "main done"
