module ForImpJS where
import Foreign.C.String

foreign import javascript "console.log('log: ' + Module.UTF8ToString($1))" clog :: CString -> IO ()
foreign import javascript "return Module.stringToNewUTF8('PRE' + Module.UTF8ToString($1))" pre :: CString -> IO CString
foreign import javascript unsafe "return $1 + $2"                           add :: Int -> Int -> Int
foreign import javascript unsafe "$1 * $2"                                  mul :: Double -> Double -> Double
-- A template literal with another one (and a ';') in a substitution is still an expression.
foreign import javascript unsafe "`${ $1 > 3 ? `big; ${$1}` : 'small' }`.length" tmplLen :: Int -> Int
-- A property may be called $0; it is not an argument.
foreign import javascript unsafe "$1 + (Math.$0 === undefined ? 1 : 0)"     propArg :: Int -> Int

hlog :: String -> IO ()
hlog t = withCString t clog

main :: IO ()
main = do
  hlog "JS log"
  hlog "JS log again"
  hlog $ show $ add 3 4
  hlog $ show $ mul 3 4
  hlog $ show $ tmplLen 5
  hlog $ show $ propArg 1
  s <- withCString "-test" $ \ p -> pre p >>= peekCString
  putStrLn s
