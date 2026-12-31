-- Copyright 2025-2026 Lennart Augustsson
-- See LICENSE file for full license.
-- A port of Neil Mitchell's filepath package, Posix and Windows
-- behaviour selected with the _isWindows primitive.
module System.FilePath(
    pathSeparator, pathSeparators, isPathSeparator,
    searchPathSeparator, isSearchPathSeparator,
    extSeparator, isExtSeparator,

    splitSearchPath,

    splitExtension,
    takeExtension, replaceExtension, (-<.>), dropExtension, addExtension, hasExtension, (<.>),
    splitExtensions, dropExtensions, takeExtensions, replaceExtensions, isExtensionOf,
    stripExtension,

    splitFileName,
    takeFileName, replaceFileName, dropFileName,
    takeBaseName, replaceBaseName,
    takeDirectory, replaceDirectory,
    combine, (</>),
    splitPath, joinPath, splitDirectories,

    splitDrive, joinDrive,
    takeDrive, hasDrive, dropDrive, isDrive,

    hasTrailingPathSeparator,
    addTrailingPathSeparator,
    dropTrailingPathSeparator,

    normalise, equalFilePath,
    makeRelative,
    isRelative, isAbsolute,
    isValid, makeValid
    ) where

import qualified Prelude(); import MiniPrelude
import Primitives(_isWindows)
import Data.Char(isAsciiLower, isAsciiUpper, toLower, toUpper)
import Data.List(breakEnd, dropWhileEnd, isSuffixOf, singleton, stripSuffix, uncons, unsnoc)
import Data.Maybe(fromMaybe)

infixr 7  <.>, -<.>
infixr 5  </>

---------------------------------------------------------------------
-- Platform Abstraction Methods (private)

isPosix :: Bool
isPosix = not isWindows

isWindows :: Bool
isWindows = _isWindows

---------------------------------------------------------------------
-- The basic functions

pathSeparator :: Char
pathSeparator = if isWindows then '\\' else '/'

pathSeparators :: String
pathSeparators = if isWindows then "\\/" else "/"

isPathSeparator :: Char -> Bool
isPathSeparator c
  | c == '/' = True
  | c == '\\' = isWindows
  | otherwise = False

searchPathSeparator :: Char
searchPathSeparator = if isWindows then ';' else ':'

isSearchPathSeparator :: Char -> Bool
isSearchPathSeparator = (== searchPathSeparator)

extSeparator :: Char
extSeparator = '.'

isExtSeparator :: Char -> Bool
isExtSeparator = (== extSeparator)

---------------------------------------------------------------------
-- Path methods (environment $PATH)

splitSearchPath :: FilePath -> [FilePath]
splitSearchPath = f
    where
    f xs = let (pre, post) = break isSearchPathSeparator xs
           in case uncons post of
             Nothing     -> g pre
             Just (_, t) -> g pre ++ f t

    g x = case uncons x of
      Nothing -> ["." | isPosix]
      Just (h, t)
        | h == '"'
        , not (null t)
        , isWindows
        , Just (i, l) <- unsnoc t
        , l == '"' -> [i]
        | otherwise -> [x]

---------------------------------------------------------------------
-- Extension methods

splitExtension :: FilePath -> (String, String)
splitExtension x
  | null nameDot = (x, "")
  | isWindows && null (dropDrive nameDot) = (x, "")
  | any isPathSeparator ext = (x, "")
  | otherwise = (init nameDot, extSeparator `cons` ext)
  where
    (nameDot, ext) = breakEnd isExtSeparator x

takeExtension :: FilePath -> String
takeExtension = snd . splitExtension

(-<.>) :: FilePath -> String -> FilePath
(-<.>) = replaceExtension

replaceExtension :: FilePath -> String -> FilePath
replaceExtension x y = dropExtension x <.> y

(<.>) :: FilePath -> String -> FilePath
(<.>) = addExtension

dropExtension :: FilePath -> FilePath
dropExtension = fst . splitExtension

addExtension :: FilePath -> String -> FilePath
addExtension file xs = case uncons xs of
  Nothing -> file
  Just (x, _) -> joinDrive a res
    where
        res = if isExtSeparator x then b ++ xs
              else b ++ (extSeparator `cons` xs)

        (a, b) = splitDrive file

hasExtension :: FilePath -> Bool
hasExtension = any isExtSeparator . takeFileName

isExtensionOf :: String -> FilePath -> Bool
isExtensionOf ext fp = case uncons ext of
  Just (x, _)
    | x == '.' -> isSuffixOf ext . takeExtensions $ fp
  _ -> isSuffixOf (extSeparator `cons` ext) . takeExtensions $ fp

stripExtension :: String -> FilePath -> Maybe FilePath
stripExtension ext path = case uncons ext of
  Just (x, _) -> let dotExt = if isExtSeparator x then ext else extSeparator `cons` ext
                 in stripSuffix dotExt path
  Nothing -> Just path

splitExtensions :: FilePath -> (FilePath, String)
splitExtensions x = (a ++ c, d)
    where
        (a, b) = splitFileName_ x
        (c, d) = break isExtSeparator b

dropExtensions :: FilePath -> FilePath
dropExtensions = fst . splitExtensions

takeExtensions :: FilePath -> String
takeExtensions = snd . splitExtensions

replaceExtensions :: FilePath -> String -> FilePath
replaceExtensions x y = dropExtensions x <.> y

---------------------------------------------------------------------
-- Drive methods

isLetter :: Char -> Bool
isLetter x = isAsciiLower x || isAsciiUpper x

splitDrive :: FilePath -> (FilePath, FilePath)
splitDrive x | isPosix = span (== '/') x
splitDrive x | Just y <- readDriveLetter x = y
splitDrive x | Just y <- readDriveUNC x = y
splitDrive x | Just y <- readDriveShare x = y
splitDrive x = ("", x)

addSlash :: FilePath -> FilePath -> (FilePath, FilePath)
addSlash a xs = (a ++ c, d)
    where (c, d) = span isPathSeparator xs

readDriveUNC :: FilePath -> Maybe (FilePath, FilePath)
readDriveUNC bs = case bs of
  (s1:s2:q:s3:xs)
    | q == '?' && all isPathSeparator [s1, s2, s3] ->
      case map toUpper xs of
          (u:n:c:s4:_)
            | u == 'U' && n == 'N' && c == 'C' && isPathSeparator s4 ->
              let (a, b) = readDriveShareName (drop 4 xs)
              in Just ((s1:s2:'?':s3:take 4 xs) ++ a, b)
          _ -> case readDriveLetter xs of
                   Just (a, b) -> Just ([s1, s2, '?', s3] ++ a, b)
                   Nothing -> Nothing
  _ -> Nothing

readDriveLetter :: FilePath -> Maybe (FilePath, FilePath)
readDriveLetter bs = case bs of
  (x:c:ys)
    | isLetter x, c == ':' -> Just $ case uncons ys of
      Just (y, _)
        | isPathSeparator y -> addSlash [x, ':'] ys
      _ -> ([x, ':'], ys)
    | otherwise -> Nothing
  _ -> Nothing

readDriveShare :: FilePath -> Maybe (FilePath, FilePath)
readDriveShare bs = case bs of
  (s1:s2:xs) | isPathSeparator s1 && isPathSeparator s2 ->
    let (a, b) = readDriveShareName xs
    in Just (s1 `cons` (s2 `cons` a), b)
  _ -> Nothing

readDriveShareName :: FilePath -> (FilePath, FilePath)
readDriveShareName name = addSlash a b
    where (a, b) = break isPathSeparator name

joinDrive :: FilePath -> FilePath -> FilePath
joinDrive = combineAlways

takeDrive :: FilePath -> FilePath
takeDrive = fst . splitDrive

dropDrive :: FilePath -> FilePath
dropDrive = snd . splitDrive

hasDrive :: FilePath -> Bool
hasDrive = not . null . takeDrive

isDrive :: FilePath -> Bool
isDrive x = not (null x) && null (dropDrive x)

---------------------------------------------------------------------
-- Operations on a filepath, as a list of directories

splitFileName :: FilePath -> (String, String)
splitFileName x = if null path
    then ("./", file)
    else (path, file)
  where
    (path, file) = splitFileName_ x

splitFileName_ :: FilePath -> (String, String)
splitFileName_ fp
  | isWindows
  , null dirSlash
  = fromMaybe (mempty, fp) (readDriveLetter fp)
  | isWindows
  = case uncons2 dirSlash of
    Just (s1, s2, bs')
      | isPathSeparator s1
      , null bs' || maybe False isIncompleteUNC (readDriveUNC dirSlash)
      -> (fp, mempty)
      | isPathSeparator s1
      , isPathSeparator s2
      , Just (s3, s4, bs'') <- uncons2 bs'
      , s3 == '?'
      , isPathSeparator s4
      , null bs''
      , Just (drive, rest) <- readDriveLetter file
      -> (dirSlash ++ drive, rest)
    _ -> (dirSlash, file)
  | otherwise
    = (dirSlash, file)
  where
    (dirSlash, file) = breakEnd isPathSeparator fp

    isIncompleteUNC (pref, suff) = null suff && not (hasPenultimateColon pref)

    hasPenultimateColon pref
      | hasTrailingPathSeparator pref
      = maybe False (maybe False ((== ':') . snd) . unsnoc . fst) . unsnoc . dropExcessTrailingPathSeparators $ pref
      | otherwise = False

    dropExcessTrailingPathSeparators x
      | hasTrailingPathSeparator x
      , let x' = dropWhileEnd isPathSeparator x
      = if null x' then singleton (last x) else addTrailingPathSeparator x'
      | otherwise = x

replaceFileName :: FilePath -> String -> FilePath
replaceFileName x y = a </> y where (a, _) = splitFileName_ x

dropFileName :: FilePath -> FilePath
dropFileName = fst . splitFileName

takeFileName :: FilePath -> FilePath
takeFileName = snd . splitFileName

takeBaseName :: FilePath -> String
takeBaseName = dropExtension . takeFileName

replaceBaseName :: FilePath -> String -> FilePath
replaceBaseName pth nam = combineAlways a (nam <.> ext)
    where
        (a, b) = splitFileName_ pth
        ext = takeExtension b

hasTrailingPathSeparator :: FilePath -> Bool
hasTrailingPathSeparator x
  | null x = False
  | otherwise = isPathSeparator $ last x

hasLeadingPathSeparator :: FilePath -> Bool
hasLeadingPathSeparator = maybe False (isPathSeparator . fst) . uncons

addTrailingPathSeparator :: FilePath -> FilePath
addTrailingPathSeparator x = if hasTrailingPathSeparator x then x else x ++ [pathSeparator]

dropTrailingPathSeparator :: FilePath -> FilePath
dropTrailingPathSeparator x =
    if hasTrailingPathSeparator x && not (isDrive x)
    then let x' = dropWhileEnd isPathSeparator x
         in if null x' then singleton (last x) else x'
    else x

takeDirectory :: FilePath -> FilePath
takeDirectory = dropTrailingPathSeparator . dropFileName

replaceDirectory :: FilePath -> String -> FilePath
replaceDirectory x dir = combineAlways dir (takeFileName x)

combine :: FilePath -> FilePath -> FilePath
combine a b | hasLeadingPathSeparator b || hasDrive b = b
            | otherwise = combineAlways a b

combineAlways :: FilePath -> FilePath -> FilePath
combineAlways a b | null a = b
                  | null b = a
                  | hasTrailingPathSeparator a = a ++ b
                  | otherwise = case a of
                      [a1, a2] | isWindows
                               , isLetter a1
                               , a2 == ':' -> a ++ b
                      _ -> a ++ pathSeparator `cons` b

(</>) :: FilePath -> FilePath -> FilePath
(</>) = combine

splitPath :: FilePath -> [FilePath]
splitPath x = [drive | not (null drive)] ++ f path
    where
        (drive, path) = splitDrive x

        f y
          | null y = []
          | otherwise = (a ++ c) : f d
            where
                (a, b) = break isPathSeparator y
                (c, d) = span isPathSeparator b

splitDirectories :: FilePath -> [FilePath]
splitDirectories = map dropTrailingPathSeparator . splitPath

joinPath :: [FilePath] -> FilePath
joinPath = foldr combine ""

---------------------------------------------------------------------
-- File name manipulators

equalFilePath :: FilePath -> FilePath -> Bool
equalFilePath a b = f a == f b
    where
        f x | isWindows = dropTrailingPathSeparator $ map toLower $ normalise x
            | otherwise = dropTrailingPathSeparator $ normalise x

makeRelative :: FilePath -> FilePath -> FilePath
makeRelative root path
  | equalFilePath root path = singleton '.'
  | takeAbs root /= takeAbs path = path
  | otherwise = f (dropAbs root) (dropAbs path)
  where
    f x y
      | null x = dropWhile isPathSeparator y
      | otherwise = let (x1, x2) = g x
                        (y1, y2) = g y
                    in if equalFilePath x1 y1 then f x2 y2 else path
    g x = (dropWhile isPathSeparator a, dropWhile isPathSeparator b)
      where (a, b) = break isPathSeparator $ dropWhile isPathSeparator x

    dropAbs x
      | Just (hd, tl) <- uncons x
      , isPathSeparator hd
      , not (hasDrive x)
      = tl
      | otherwise
      = dropDrive x

    takeAbs x
      | Just (hd, _) <- uncons x
      , isPathSeparator hd
      , not (hasDrive x)
      = singleton pathSeparator
      | otherwise
      = map (\y -> if isPathSeparator y then pathSeparator else toLower y) $ takeDrive x

normalise :: FilePath -> FilePath
normalise filepath =
  result ++
  (if addPathSeparator
       then singleton pathSeparator
       else mempty)
  where
    (drv, pth) = splitDrive filepath

    result = joinDrive' (normaliseDrive drv) (f pth)

    joinDrive' d p
      = if null d && null p
           then singleton '.'
           else joinDrive d p

    addPathSeparator = isDirPath pth
      && not (hasTrailingPathSeparator result)
      && not (isRelativeDrive drv)

    isDirPath xs = hasTrailingPathSeparator xs
        || not (null xs) && last xs == '.'
           && hasTrailingPathSeparator (init xs)

    f = joinPath . dropDots . propSep . splitDirectories

    propSep (x:xs)
      | all isPathSeparator x = singleton pathSeparator : xs
      | otherwise                   = x : xs
    propSep [] = []

    dropDots = filter (singleton '.' /=)

normaliseDrive :: FilePath -> FilePath
normaliseDrive bs
  | null bs = mempty
  | isPosix = [pathSeparator]
  | Just (drv, _) <- readDriveLetter x2 =
      case drv of
        [x, ':'] -> [toUpper x, ':']
        (x:':':_) -> [toUpper x, ':', pathSeparator]
        _ -> x2
  | otherwise = x2
    where
        x2 = map repSlash bs
        repSlash x = if isPathSeparator x then pathSeparator else x

---------------------------------------------------------------------
-- Validity

isBadCHARacter :: Char -> Bool
isBadCHARacter x = x >= '\NUL' && x <= '\US'
  || x `elem` "<>:\"|?*"

badElements :: [FilePath]
badElements =
    ["CON","PRN","AUX","NUL","CLOCK$"
    ,"COM1","COM2","COM3","COM4","COM5","COM6","COM7","COM8","COM9"
    ,"LPT1","LPT2","LPT3","LPT4","LPT5","LPT6","LPT7","LPT8","LPT9"]

isValid :: FilePath -> Bool
isValid path
  | null path = False
  | '\NUL' `elem` path = False
  | isPosix = True
  | otherwise =
      not (any isBadCHARacter x2) &&
      not (any f $ splitDirectories x2) &&
      not (isJust (readDriveShare x1) && all isPathSeparator x1) &&
      not (isJust (readDriveUNC x1) && not (hasTrailingPathSeparator x1))
    where
      (x1, x2) = splitDrive path
      f x = map toUpper (dropWhileEnd (== ' ') $ dropExtensions x) `elem` badElements

makeValid :: FilePath -> FilePath
makeValid path
  | null path = "_"
  | isPosix = map (\x -> if x == '\NUL' then '_' else x) path
  | isJust (readDriveShare drv) && all isPathSeparator drv = take 2 drv ++ "drive"
  | isJust (readDriveUNC drv) && not (hasTrailingPathSeparator drv) =
      makeValid (drv ++ (pathSeparator `cons` pth))
  | otherwise = joinDrive drv $ validElements $ validCHARs pth

  where
    (drv, pth) = splitDrive path

    validCHARs = map f
    f x = if isBadCHARacter x then '_' else x

    validElements = joinPath . map g . splitPath
    g x = h a ++ b
        where (a, b) = break isPathSeparator x
    h x = if map toUpper (dropWhileEnd (== ' ') a) `elem` badElements then snoc a '_' <.> b else x
        where (a, b) = splitExtensions x

isRelative :: FilePath -> Bool
isRelative x = null drive || isRelativeDrive drive
    where drive = takeDrive x

isRelativeDrive :: FilePath -> Bool
isRelativeDrive x =
    maybe False (not . hasTrailingPathSeparator . fst) (readDriveLetter x)

isAbsolute :: FilePath -> Bool
isAbsolute = not . isRelative

---------------------------------------------------------------------
-- Small local helpers

cons :: Char -> String -> String
cons = (:)

snoc :: String -> Char -> String
snoc str c = str ++ [c]

mempty :: String
mempty = ""

uncons2 :: [a] -> Maybe (a, a, [a])
uncons2 [] = Nothing
uncons2 [_] = Nothing
uncons2 (x : y : zs) = Just (x, y, zs)
