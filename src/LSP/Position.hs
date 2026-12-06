-- See LICENSE file for full license.
-- | Conversions between MicroHs source locations and LSP positions,
-- finding the identifier under the cursor, and file URIs.
--
-- MicroHs lexer columns start at 1, and a TAB moves to the next of 1, 9, 17, ...
-- LSP lines start at 0, and characters start at 0 and count UTF-16 code units.
module LSP.Position(
  lineOf,
  lexColToIndex,
  indexToChar,
  charToIndex,
  tokenEnd,
  identAt,
  prefixAt,
  uriToPath,
  pathToUri,
  ) where
import Data.Char
import Data.List
import MicroHs.Ident(isIdentChar, isOperChar)

-- | Line n (counting from 0) of a text, without a trailing CR.
lineOf :: String -> Int -> String
lineOf text n =
  case drop n (lines text) of
    l : _ | n >= 0 -> filter (/= '\r') l
    _ -> ""

utf16Len :: Char -> Int
utf16Len c = if ord c >= 0x10000 then 2 else 1

-- | The index (in Chars) of a lexer column in a line.
lexColToIndex :: String -> Int -> Int
lexColToIndex line col = go 1 0 line
  where
    go c i _ | c >= col = i
    go c i ('\t' : r) = go (((c + 7) `quot` 8) * 8 + 1) (i + 1) r
    go c i (_ : r) = go (c + 1) (i + 1) r
    go _ i [] = i

-- | The LSP character offset of a Char index.
indexToChar :: String -> Int -> Int
indexToChar line i = sum (map utf16Len (take i line))

-- | The Char index of an LSP character offset.
charToIndex :: String -> Int -> Int
charToIndex line ch = go 0 0 line
  where
    go u i _ | u >= ch = i
    go u i (c : r) = go (u + utf16Len c) (i + 1) r
    go _ i [] = i

-- | Split a line into tokens, as (start, end) Char indices, of
-- possibly qualified identifiers and operators.  Everything else is skipped.
-- This is approximate: it knows nothing about strings and comments.
lineTokens :: String -> [(Int, Int)]
lineTokens = go 0
  where
    go _ [] = []
    go k s@(c : r)
      | isIdentChar c = let n = qual s in (k, k + n) : go (k + n) (drop n s)
      | isOperChar c  = let n = length (takeWhile isOperChar s) in (k, k + n) : go (k + n) (drop n s)
      | otherwise     = go (k + 1) r
    -- Length of an identifier, maybe qualified, or a qualified operator.
    qual s =
      let n = length (takeWhile isIdentChar s)
          upper = isUpper (head s)
      in  case drop n s of
            '.' : d : _ | upper && isIdentChar d -> n + 1 + qual (drop (n + 1) s)
                        | upper && isOperChar d  -> n + 1 + length (takeWhile isOperChar (drop (n + 1) s))
            _ -> n

-- | The Char index where the token starting at index i ends.
tokenEnd :: String -> Int -> Int
tokenEnd line i =
  case [ e | (s, e) <- lineTokens line, s == i ] of
    e : _ -> e
    [] -> if i < length line then i + 1 else i

-- | The identifier or operator at, or just before, a Char index,
-- with its start and end index.
identAt :: String -> Int -> Maybe (String, Int, Int)
identAt line i =
  case [ t | t@(s, e) <- toks, s <= i && i < e ] ++ [ t | t@(_, e) <- toks, e == i ] of
    (s, e) : _ -> Just (take (e - s) (drop s line), s, e)
    [] -> Nothing
  where toks = lineTokens line

-- | The part of an identifier before the cursor, for completion.
prefixAt :: String -> Int -> String
prefixAt line i =
  case [ s | (s, e) <- lineTokens line, s < i && i <= e ] of
    s : _ | isIdentChar (line !! s) -> take (i - s) (drop s line)
    _ -> ""

----------------------------------------------------------------
-- file: URIs, Unix style only.

uriToPath :: String -> FilePath
uriToPath u =
  case stripPrefix "file://" u of
    Just p  -> unescape p
    Nothing -> u
  where
    unescape s@('%' : _) =
      case pctBytes s of
        ([], _) -> '%' : unescape (drop 1 s)
        (bs, r) -> utf8Decode bs ++ unescape r
    unescape (c : r) = c : unescape r
    unescape [] = []
    pctBytes ('%' : a : b : r) | isHexDigit a && isHexDigit b =
      let (bs, r') = pctBytes r in (digitToInt a * 16 + digitToInt b : bs, r')
    pctBytes r = ([], r)

pathToUri :: FilePath -> String
pathToUri p = "file://" ++ concatMap enc p
  where
    enc c | isAscii c && (isAlphaNum c || c `elem` "/-._~") = [c]
          | otherwise = concatMap pct (utf8Encode c)
    pct b = ['%', toUpper (intToDigit (b `quot` 16)), toUpper (intToDigit (b `rem` 16))]

utf8Encode :: Char -> [Int]
utf8Encode c
  | o < 0x80    = [o]
  | o < 0x800   = [0xC0 + o `quot` 0x40, cont o]
  | o < 0x10000 = [0xE0 + o `quot` 0x1000, cont (o `quot` 0x40), cont o]
  | otherwise   = [0xF0 + o `quot` 0x40000, cont (o `quot` 0x1000), cont (o `quot` 0x40), cont o]
  where o = ord c
        cont x = 0x80 + x `rem` 0x40

utf8Decode :: [Int] -> String
utf8Decode (b : bs)
  | b < 0x80 = chr b : utf8Decode bs
  | b >= 0xF0, c1 : c2 : c3 : r <- bs = chr ((b - 0xF0) * 0x40000 + (c1 - 0x80) * 0x1000 + (c2 - 0x80) * 0x40 + (c3 - 0x80)) : utf8Decode r
  | b >= 0xE0, c1 : c2 : r <- bs      = chr ((b - 0xE0) * 0x1000 + (c1 - 0x80) * 0x40 + (c2 - 0x80)) : utf8Decode r
  | b >= 0xC0, c1 : r <- bs           = chr ((b - 0xC0) * 0x40 + (c1 - 0x80)) : utf8Decode r
  | otherwise = '\xFFFD' : utf8Decode bs
utf8Decode [] = []
