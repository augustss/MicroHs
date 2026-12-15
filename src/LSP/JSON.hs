-- See LICENSE file for full license.
-- | A small JSON library, just enough for the Language Server Protocol.
module LSP.JSON(
  JSON(..),
  parseJSON,
  renderJSON,
  field, path,
  getString, getInt, getArray,
  ) where
import Data.Char

data JSON
  = JNull
  | JBool Bool
  | JInt Integer
  | JDouble Double
  | JString String
  | JArray [JSON]
  | JObject [(String, JSON)]
  deriving (Show, Eq)

field :: String -> JSON -> Maybe JSON
field k (JObject kvs) = lookup k kvs
field _ _ = Nothing

path :: [String] -> JSON -> Maybe JSON
path ks j = foldl (\ mj k -> mj >>= field k) (Just j) ks

getString :: JSON -> Maybe String
getString (JString s) = Just s
getString _ = Nothing

getInt :: JSON -> Maybe Int
getInt (JInt i) = Just (fromInteger i)
getInt (JDouble d) = Just (truncate d)
getInt _ = Nothing

getArray :: JSON -> Maybe [JSON]
getArray (JArray js) = Just js
getArray _ = Nothing

----------------------------------------------------------------
-- Parsing.
-- Every parser consumes the white space after what it parsed.

type Parser a = String -> Maybe (a, String)

parseJSON :: String -> Maybe JSON
parseJSON s =
  case pValue (skipWS s) of
    Just (v, "") -> Just v
    _ -> Nothing

skipWS :: String -> String
skipWS = dropWhile isSpace

pValue :: Parser JSON
pValue s =
  case s of
    '{' : r -> pObject (skipWS r)
    '[' : r -> pArray (skipWS r)
    '"' : r -> do
      (str, r') <- pString r
      Just (JString str, skipWS r')
    'n':'u':'l':'l':r -> Just (JNull, skipWS r)
    't':'r':'u':'e':r -> Just (JBool True, skipWS r)
    'f':'a':'l':'s':'e':r -> Just (JBool False, skipWS r)
    c : _ | c == '-' || isDigit c -> pNumber s
    _ -> Nothing

pObject :: Parser JSON
pObject ('}' : r) = Just (JObject [], skipWS r)
pObject s0 = go [] s0
  where
    go acc ('"' : r) = do
      (k, r1) <- pString r
      case skipWS r1 of
        ':' : r2 -> do
          (v, r3) <- pValue (skipWS r2)
          case r3 of
            ',' : r4 -> go ((k, v) : acc) (skipWS r4)
            '}' : r4 -> Just (JObject (reverse ((k, v) : acc)), skipWS r4)
            _ -> Nothing
        _ -> Nothing
    go _ _ = Nothing

pArray :: Parser JSON
pArray (']' : r) = Just (JArray [], skipWS r)
pArray s0 = go [] s0
  where
    go acc r = do
      (v, r1) <- pValue r
      case r1 of
        ',' : r2 -> go (v : acc) (skipWS r2)
        ']' : r2 -> Just (JArray (reverse (v : acc)), skipWS r2)
        _ -> Nothing

-- The opening quote has been consumed.  Does not skip white space after the string.
pString :: Parser String
pString = go []
  where
    go acc ('"' : r) = Just (reverse acc, r)
    go acc ('\\' : c : r) =
      case c of
        '"'  -> go ('"'  : acc) r
        '\\' -> go ('\\' : acc) r
        '/'  -> go ('/'  : acc) r
        'b'  -> go ('\b' : acc) r
        'f'  -> go ('\f' : acc) r
        'n'  -> go ('\n' : acc) r
        'r'  -> go ('\r' : acc) r
        't'  -> go ('\t' : acc) r
        'u'  -> do
          (h, r1) <- hex4 r
          if isHigh h then
            case r1 of
              '\\' : 'u' : r2 | Just (l, r3) <- hex4 r2, isLow l ->
                go (chr (0x10000 + (h - 0xD800) * 0x400 + (l - 0xDC00)) : acc) r3
              _ -> go (replacement : acc) r1
          else if isLow h then
            go (replacement : acc) r1
          else
            go (chr h : acc) r1
        _ -> Nothing
    go acc (c : r) = go (c : acc) r
    go _ [] = Nothing
    hex4 r =
      case splitAt 4 r of
        (ds, r') | length ds == 4 && all isHexDigit ds -> Just (foldl (\ n d -> n * 16 + digitToInt d) 0 ds, r')
        _ -> Nothing
    isHigh h = h >= 0xD800 && h < 0xDC00
    isLow  l = l >= 0xDC00 && l < 0xE000
    replacement = '\xFFFD'

pNumber :: Parser JSON
pNumber s =
  let (sign, r0) = case s of
                     '-' : r -> ("-", r)
                     _ -> ("", s)
      (ds, r1) = span isDigit r0
      (frac, r2) = case r1 of
                     '.' : r | (fs@(_:_), r') <- span isDigit r -> ('.' : fs, r')
                     _ -> ("", r1)
      (ex, r3) = case r2 of
                   e : r | e == 'e' || e == 'E' ->
                     let (sg, r') = case r of
                                      c : rest | c == '+' || c == '-' -> ([c], rest)
                                      _ -> ("", r)
                         (es, r'') = span isDigit r'
                     in  if null es then ("", r2) else ('e' : filter (/= '+') sg ++ es, r'')
                   _ -> ("", r2)
  in  if null ds then
        Nothing
      else if null frac && null ex then
        Just (JInt (read (sign ++ ds)), skipWS r3)
      else
        let str = sign ++ ds ++ (if null frac then ".0" else frac) ++ ex
        in  case reads str of
              [(d, "")] -> Just (JDouble d, skipWS r3)
              _ -> Nothing

----------------------------------------------------------------
-- Rendering.
-- The output is pure ASCII (everything else is \u-escaped), so its length
-- in characters is its length in bytes.

renderJSON :: JSON -> String
renderJSON j0 = go j0 ""
  where
    go JNull = showString "null"
    go (JBool b) = showString (if b then "true" else "false")
    go (JInt i) = shows i
    go (JDouble d) = shows d
    go (JString s) = renderString s
    go (JArray js) = showChar '[' . commas (map go js) . showChar ']'
    go (JObject kvs) = showChar '{' . commas [ renderString k . showChar ':' . go v | (k, v) <- kvs ] . showChar '}'
    commas [] = id
    commas (x : xs) = x . foldr (\ y r -> showChar ',' . y . r) id xs

renderString :: String -> ShowS
renderString s rest = '"' : foldr esc ('"' : rest) s
  where
    esc c r
      | c == '"'  = '\\' : '"'  : r
      | c == '\\' = '\\' : '\\' : r
      | c == '\n' = '\\' : 'n'  : r
      | c == '\r' = '\\' : 'r'  : r
      | c == '\t' = '\\' : 't'  : r
      | o < 0x20 || (o >= 0x7f && o < 0x10000) = u o r
      | o >= 0x10000 = let o' = o - 0x10000 in u (0xD800 + o' `quot` 0x400) (u (0xDC00 + o' `rem` 0x400) r)
      | otherwise = c : r
      where o = ord c
    u n r = '\\' : 'u' : [ intToDigit ((n `quot` d) `rem` 16) | d <- [4096, 256, 16, 1] ] ++ r
