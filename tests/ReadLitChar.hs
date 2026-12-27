module ReadLitChar(main) where
import Data.Char
import qualified Text.Read.Internal as TRI

main :: IO ()
main = do
  let cases =
        [ "", "a", "\\nHello", "\\b101", "\\B101", "\\o77", "\\O77", "\\x41", "\\X41"
        , "\\123\\&4", "\\123\\&\\&4", "\\&a", "\\SOH", "\\SO", "\\SO\\&H", "\\SOX"
        , "\\^@", "\\^A", "\\^[", "\\^\\", "\\^^", "\\^_", "\\^a", "\\^"
        , "\\999999999999999999999999", "\\00000000000000000000000065"
        , "\\1114111", "\\1114112", "\\x10ffff", "\\x110000", "\\o4177777", "\\o4200000"
        , "\\q", "\\'", "\\\"", "\\\\", "\\", "\\o", "\\x", "\\o8", "\\xg"
        , "a\\&b", "\\n\\&x", "\\NULx", "\\DELx", "\\SPx", "\\BEL", "\\ ", "\\&"
        ]
  print $ all (\ s -> readLitChar s == TRI.readLitChar s && lexLitChar s == TRI.lexLitChar s) cases
  mapM_ (\ s -> print (readLitChar s, lexLitChar s))
    [ "", "a", "\\nHello", "\\b101", "\\o77", "\\x41", "\\123\\&4", "\\&a"
    , "\\SOH", "\\SO", "\\SO\\&H", "\\SOX", "\\^@", "\\^A", "\\^_", "\\^a"
    , "\\999999999999999999999999", "\\00000000000000000000000065"
    , "\\1114111", "\\1114112", "\\x10ffff", "\\x110000", "\\q", "a\\&b"
    ]
  let chars = map chr ([0..256] ++ [0x3bb, 0x1000, 0x1f600, 0x10ffff])
  print $ all (\ c -> readLitChar (showLitChar c "H9") == [(c, "H9")]) chars
