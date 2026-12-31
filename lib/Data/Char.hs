-- Copyright 2023 Lennart Augustsson
-- See LICENSE file for full license.
module Data.Char(
  Char, String,
  chr, ord,
  isLower, isUpper,
  isAsciiLower, isAsciiUpper,
  isAlpha, isLetter, isAlphaNum,
  isDigit, isOctDigit, isHexDigit,
  isNumber,
  isSymbol, isPunctuation,
  isSpace,
  isControl,
  U.isMark,
  isSeparator,
  isAscii, isLatin1,
  isPrint,
  U.GeneralCategory(..),
  U.generalCategory,
  digitToInt,
  intToDigit,
  toLower, toUpper, toTitle,
  showLitChar, lexLitChar, readLitChar,
  ) where
import qualified Prelude()              -- do not import Prelude
import Primitives
import Control.Error
import Data.Bool
import Data.Bounded
import Data.Char_Type
import {-# SOURCE #-} qualified Data.Char.Unicode as U
import Data.Eq
import Data.Function
import Data.Int.Int
import Data.List_Type
import Data.Num
import Data.Ord
import Text.Show

instance Eq Char where
  (==) = primCharEQ
  (/=) = primCharNE

instance Ord Char where
  compare = primCharCompare
  (<)  = primCharLT
  (<=) = primCharLE
  (>)  = primCharGT
  (>=) = primCharGE

instance Bounded Char where
  minBound = primChr 0
  maxBound = primChr 0x10ffff

chr :: Int -> Char
chr i
  | primIntToWord i `primWordLE` 0x10ffff = primChr i
  | otherwise = error "Data.Char.chr: invalid codepoint"

ord :: Char -> Int
ord = primOrd

isLower :: Char -> Bool
isLower c =
  if c <= '\177' then
     isAsciiLower c
  else
     U.isLower c

isAsciiLower :: Char -> Bool
isAsciiLower c = 'a' <= c && c <= 'z'

isUpper :: Char -> Bool
isUpper c =
  if isAscii c then
    isAsciiUpper c
  else
    U.isUpper c

isAsciiUpper :: Char -> Bool
isAsciiUpper c = 'A' <= c && c <= 'Z'

isAlpha :: Char -> Bool
isAlpha c =
  if isAscii c then
    isLower c || isUpper c
  else
    U.isAlpha c

isLetter :: Char -> Bool
isLetter = isAlpha

isDigit :: Char -> Bool
isDigit c = '0' <= c && c <= '9'

isOctDigit :: Char -> Bool
isOctDigit c = '0' <= c && c <= '7'

isHexDigit :: Char -> Bool
isHexDigit c = isDigit c || ('a' <= c && c <= 'f') || ('A' <= c && c <= 'F')

isAlphaNum :: Char -> Bool
isAlphaNum c =
  if isAscii c then
    isAlpha c || isDigit c
  else
    U.isAlphaNum c

isNumber :: Char -> Bool
isNumber c =
  if isAscii c then
    isDigit c
  else
    U.isNumber c

isSymbol :: Char -> Bool
isSymbol c =
 if isAscii c then
   c `xelem` "$+<=>^`|~"
 else
   U.isSymbol c

isPunctuation :: Char -> Bool
isPunctuation c =
  if isAscii c then
    c `xelem` "!\"#%&'()*,-./:;?@[\\]_{}"
  else
    U.isPunctuation c

-- Don't want to import Data.List
xelem :: Char -> [Char] -> Bool
xelem _ [] = False
xelem d (c:cs) = d == c || xelem d cs

isPrint :: Char -> Bool
isPrint c =
  if isAscii c then
    ' ' <= c && c <= '~'
  else
    U.isPrint c

isSpace :: Char -> Bool
isSpace c =
  if isAscii c then
    c == ' ' || (c <= '\r' && '\t' <= c)
  else
    U.isSpace c

isControl :: Char -> Bool
isControl c = c <= '\31' || c == '\127'

isSeparator :: Char -> Bool
isSeparator c =
  if isAscii c then
    c == ' '
  else
    U.isSeparator c

isAscii :: Char -> Bool
isAscii c = c <= '\127'

isLatin1 :: Char -> Bool
isLatin1 c = c <= '\255'

digitToInt :: Char -> Int
digitToInt c | isDigit c            = ord c - ord '0'
             | 'a' <= c && c <= 'f' = ord c - (ord 'a' - 10)
             | 'A' <= c && c <= 'F' = ord c - (ord 'A' - 10)
             | otherwise            = error "digitToInt"

intToDigit :: Int -> Char
intToDigit i | w `primWordLT` 10 = primChr (ord '0' + i)
             | w `primWordLT` 16 = primChr (ord 'a' - 10 + i)
             | otherwise = error "intToDigit"
  where
    w = primIntToWord i

toLower :: Char -> Char
toLower c | isAsciiUpper c = primChr (ord c - ord 'A' + ord 'a')
          | isAscii c = c
          | True = U.toLower c

toUpper :: Char -> Char
toUpper c | isAsciiLower c = primChr (ord c - ord 'a' + ord 'A')
          | isAscii c = c
          | True = U.toUpper c

toTitle :: Char -> Char
toTitle c | isAsciiLower c = primChr (ord c - ord 'a' + ord 'A')
          | isAscii c = c
          | True = U.toTitle c

instance Show Char where
  showsPrec _ '\'' = showString "'\\''"
  showsPrec _ c = showChar '\'' . showLitChar c . showChar '\''
  showList    s = showChar '"'  . f s
    where f [] = showChar '"'
          f (c:cs) =
            if c == '"' then showString "\\\"" . f cs
            else showLitChar c . f cs

showLitChar :: Char -> ShowS
showLitChar c s | isAscii c && isPrint c && c /= '\\' = c : s
showLitChar c rest =
  let
    needDigitProtect =
      case rest of
        [] -> False
        c : _ -> isDigit c
    needHProtect =
      case rest of
        'H' : _ -> True
        _ -> False
    spec :: [(Char, String)]
    spec = [('\NUL', "NUL"), ('\SOH', "SOH"), ('\STX', "STX"),
            ('\ETX', "ETX"), ('\EOT', "EOT"), ('\ENQ', "ENQ"), ('\ACK', "ACK"),
            ('\a', "a"), ('\b', "b"), ('\t', "t"), ('\n', "n"),
            ('\v', "v"), ('\f', "f"), ('\r', "r"), ('\\', "\\"),
            ('\SO', "SO"), ('\SI', "SI"), ('\DLE', "DLE"), ('\DC1', "DC1"), ('\DC2', "DC2"),
            ('\DC3', "DC3"), ('\DC4', "DC4"), ('\NAK', "NAK"), ('\SYN', "SYN"),
            ('\ETB', "ETB"), ('\CAN', "CAN"), ('\EM', "EM"), ('\SUB', "SUB"),
            ('\ESC', "ESC"), ('\FS', "FS"), ('\GS', "GS"), ('\RS', "RS"), ('\US', "US"),
            ('\DEL', "DEL")
           ]
    look [] = ("\\"::String) ++ show (ord c) ++ if needDigitProtect then "\\&"::String else ""
    look ((d,s):xs) = if d == c then '\\':s ++ (if c == '\SO' && needHProtect then "\\&"::String else "") else look xs
  in look spec ++ rest

-- | Read a string representation of a character, using Haskell
-- source-language escape conventions.  For example:
--
-- > lexLitChar "\\nHello" == [("\\n", "Hello")]
lexLitChar :: String -> [(String, String)]
lexLitChar = parseLitChar (\ _ lit rest -> (lit, rest))

-- | Read a string representation of a character, using Haskell
-- source-language escape conventions, and convert it to the character
-- that it encodes.  For example:
--
-- > readLitChar "\\nHello" == [('\n', "Hello")]
readLitChar :: String -> [(Char, String)]
readLitChar = parseLitChar (\ c _ rest -> (c, rest))

parseLitChar :: (Char -> String -> String -> a) -> String -> [a]
parseLitChar _ [] = []
parseLitChar k ('\\':s) =
  case s of
    'a':cs  -> done '\a'  "\\a"  cs
    'b':cs  -> done '\b'  "\\b"  cs
    'f':cs  -> done '\f'  "\\f"  cs
    'n':cs  -> done '\n'  "\\n"  cs
    'r':cs  -> done '\r'  "\\r"  cs
    't':cs  -> done '\t'  "\\t"  cs
    'v':cs  -> done '\v'  "\\v"  cs
    '\\':cs -> done '\\'  "\\\\" cs
    '"':cs  -> done '"'   "\\\"" cs
    '\'':cs -> done '\''  "\\'"  cs
    '^':c:cs | '@' <= c && c <= '_' -> done (primChr (ord c - ord '@')) ['\\', '^', c] cs
    c:cs | c == 'o' || c == 'O' -> readNum 8 isOctDigit ['\\', c] cs
    c:cs | c == 'x' || c == 'X' -> readNum 16 isHexDigit ['\\', c] cs
    c:_  | isDigit c -> readNum 10 isDigit "\\" s
    _ -> matchAscii asciiNames s
  where
    done r lit rest = [k r lit (dropEmpties rest)]

    readNum base isD pfx ds =
      case spanDigits ds of
        ([], _) -> []
        (digs, rest) ->
          let n = foldNum 0 digs
          in  if n <= 0x10ffff then done (primChr n) (pfx ++ digs) rest else []
      where
        spanDigits [] = ([], [])
        spanDigits xs@(c:cs)
          | isD c = case spanDigits cs of (ys, zs) -> (c:ys, zs)
          | otherwise = ([], xs)
        foldNum acc [] = acc
        foldNum acc (c:cs) =
          let acc' = if acc > 0x10ffff then acc else acc * base + digitToInt c
          in  foldNum acc' cs

    matchAscii [] _ = []
    matchAscii ((c, name):xs) cs =
      case stripPfx name cs of
        [rest] -> done c ('\\':name) rest
        _ -> matchAscii xs cs
      where
        stripPfx [] ys = [ys]
        stripPfx (p:ps) (y:ys) | p == y = stripPfx ps ys
        stripPfx _ _ = []

    -- \SOH must come before \SO (maximal munch, Haskell 2010 section 2.6).
    asciiNames :: [(Char, String)]
    asciiNames =
      [ ('\NUL', "NUL"), ('\SOH', "SOH"), ('\STX', "STX"), ('\ETX', "ETX"),
        ('\EOT', "EOT"), ('\ENQ', "ENQ"), ('\ACK', "ACK"), ('\BEL', "BEL"),
        ('\BS',  "BS"),  ('\HT',  "HT"),  ('\LF',  "LF"),  ('\VT',  "VT"),
        ('\FF',  "FF"),  ('\CR',  "CR"),  ('\SO',  "SO"),  ('\SI',  "SI"),
        ('\DLE', "DLE"), ('\DC1', "DC1"), ('\DC2', "DC2"), ('\DC3', "DC3"),
        ('\DC4', "DC4"), ('\NAK', "NAK"), ('\SYN', "SYN"), ('\ETB', "ETB"),
        ('\CAN', "CAN"), ('\EM',  "EM"),  ('\SUB', "SUB"), ('\ESC', "ESC"),
        ('\FS',  "FS"),  ('\GS',  "GS"),  ('\RS',  "RS"),  ('\US',  "US"),
        ('\SP',  "SP"),  ('\DEL', "DEL")
      ]
parseLitChar k (c:cs) = [k c [c] (dropEmpties cs)]

dropEmpties :: String -> String
dropEmpties ('\\':'&':cs) = dropEmpties cs
dropEmpties cs = cs
