-- See LICENSE file for full license.
-- | Just enough of a .cabal file to find where the sources of a package are.
module LSP.Cabal(cabalSourceDirs, sourceDirs) where
import Control.Exception
import Data.Char
import Data.Either(fromRight)
import Data.List
import System.Directory(getDirectoryContents)
import System.FilePath
import System.Info(os)

-- | The source directories of the package that a file is in:
-- the hs-source-dirs of the nearest .cabal file, in the directory of the file or above it.
cabalSourceDirs :: FilePath -> IO [FilePath]
cabalSourceDirs file = up (takeDirectory file)
  where
    up dir = do
      fs <- safely [] (getDirectoryContents dir)
      case sort [ f | f <- fs, takeExtension f == ".cabal", f /= ".cabal" ] of
        f : _ -> do
          text <- safely "" (readFile (dir </> f) >>= \ s -> length s `seq` return s)
          return [ if d == "." then dir else normalise (dir </> d) | d <- sourceDirs text ]
        [] -> let dir' = takeDirectory dir
              in  if dir' == dir then return [] else up dir'

-- The result of an action, or a default if it fails.
safely :: a -> IO a -> IO a
safely d io = fromRight d <$> tryAll io
  where tryAll :: IO b -> IO (Either SomeException b)
        tryAll = try

-- | The hs-source-dirs of a .cabal file, as mhs sees them, for all components.
-- A component with none has ".".
-- A condition is evaluated if it only depends on the compiler (impl(mhs) is true),
-- the flags (which have their default values), and the operating system.
-- Of other conditionals both branches are used.
-- XXX Sections in braces are not handled, only indented ones.
sourceDirs :: String -> [FilePath]
sourceDirs text = nub (dirs top)
  where
    top = forest [ (length sp, dropWhileEnd isSpace l)
                 | (sp, l) <- map (span isSpace) (lines text), not (null l), not ("--" `isPrefixOf` l) ]

    flags = [ (f, null [ () | Node d _ <- cs, Just ("default", v) <- [field d], map toLower v == "false" ])
            | Node l cs <- top, ["flag", f] <- [words (map toLower l)] ]

    dirs [] = []
    dirs (Node l cs : rest)
      | Just (f, v) <- field l = [ d | f == "hs-source-dirs", d <- splitDirs (unwords (v : concatMap flatten cs)) ] ++ dirs rest
      | "if" : c <- ws = branches (Just True) c cs rest
      | k : _ <- ws, k `elem` components, null (dirs cs) = "." : dirs rest
      | otherwise = dirs cs ++ dirs rest
      where ws = words (map toLower l)

    -- The branches of an if.  The first argument tells if no earlier branch was taken.
    branches open c cs rest =
      [ d | this /= Just False, d <- dirs cs ] ++
      case rest of
        Node l cs' : rest'
          | ["else"] <- ws      -> [ d | open' /= Just False, d <- dirs cs' ] ++ dirs rest'
          | "elif" : c' <- ws   -> branches open' c' cs' rest'
          where ws = words (map toLower l)
        _ -> dirs rest
      where b = cond flags (concat c)
            this = andT open b
            open' = andT open (notT b)

components :: [String]
components = ["library", "executable", "test-suite", "benchmark", "foreign-library"]

-- A line, and the lines below it that are indented more:
-- the body of a section, or the rest of the value of a field.
data Tree = Node String [Tree]

forest :: [(Int, String)] -> [Tree]
forest [] = []
forest ((n, s) : ls) = Node s (forest sub) : forest rest
  where (sub, rest) = span ((> n) . fst) ls

flatten :: Tree -> [String]
flatten (Node s ts) = s : concatMap flatten ts

-- A field, NAME: VALUE.  The name is returned in lower case.
field :: String -> Maybe (String, String)
field s =
  case span (\ c -> isAlphaNum c || c == '-' || c == '_') s of
    (n@(_ : _), r) | ':' : v <- dropWhile isSpace r -> Just (map toLower n, dropWhile isSpace v)
    _ -> Nothing

-- The directories in the value of a field: separated by spaces or commas, and maybe quoted.
splitDirs :: String -> [FilePath]
splitDirs s =
  case dropWhile sep s of
    []      -> []
    '"' : r -> let (d, r') = break (== '"') r in d : splitDirs (drop 1 r')
    r       -> let (d, r') = break sep r in d : splitDirs r'
  where sep c = isSpace c || c == ','

-- The value of a condition, in lower case and without spaces, if it is known.
cond :: [(String, Bool)] -> String -> Maybe Bool
cond flags s =
  case pOr s of
    Just (v, "") -> v
    _ -> Nothing
  where
    pOr t = do
      (a, r) <- pAnd t
      case r of
        '|' : '|' : r' -> do (b, r'') <- pOr r'; Just (notT (andT (notT a) (notT b)), r'')
        _ -> Just (a, r)
    pAnd t = do
      (a, r) <- pNot t
      case r of
        '&' : '&' : r' -> do (b, r'') <- pAnd r'; Just (andT a b, r'')
        _ -> Just (a, r)
    pNot ('!' : t) = do (a, r) <- pNot t; Just (notT a, r)
    pNot ('(' : t) = do
      (a, r) <- pOr t
      case r of
        ')' : r' -> Just (a, r')
        _ -> Nothing
    pNot t =
      case span isAlpha t of
        ("true", r)  -> Just (Just True, r)
        ("false", r) -> Just (Just False, r)
        (f, '(' : r) | (a, ')' : r') <- break (== ')') r -> Just (test f a, r')
        _ -> Nothing
    -- A version in impl is not looked at, e.g., impl(mhs >= 0.10) is true.
    test "impl" a = Just (takeWhile isAlphaNum a == "mhs")
    test "flag" a = lookup a flags
    test "os" a   = Just (osName a == osName (map toLower os))
    test _ _      = Nothing

-- Cabal has several names for some operating systems.
osName :: String -> String
osName s | s `elem` ["mingw32", "win32", "cygwin32"] = "windows"
         | s == "darwin" = "osx"
         | s == "solaris2" = "solaris"
         | otherwise = s

-- Truth values that may be unknown.
notT :: Maybe Bool -> Maybe Bool
notT = fmap not

andT :: Maybe Bool -> Maybe Bool -> Maybe Bool
andT (Just False) _ = Just False
andT _ (Just False) = Just False
andT (Just True) (Just True) = Just True
andT _ _ = Nothing
