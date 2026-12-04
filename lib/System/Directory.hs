module System.Directory(
    createDirectory
  , createDirectoryIfMissing
  , removeDirectory
  , removeDirectoryRecursive
  , removePathForcibly
  , renameDirectory
  , listDirectory
  , getDirectoryContents
  , getCurrentDirectory
  , setCurrentDirectory
  , withCurrentDirectory

  , getHomeDirectory
--  , XdgDirectory(..)
--  , getXdgDirectory
--  , XdgDirectoryList(..)
--  , getXdgDirectoryList
--  , getAppUserDataDirectory
--  , getUserDocumentsDirectory
  , getTemporaryDirectory

--  , getExecSearchPath

  , removeFile
  , renameFile
  , renamePath
  , copyFile
--  , copyFileWithMetadata
  , getFileSize

  , canonicalizePath
  , makeAbsolute
  , makeRelativeToCurrentDirectory

  , doesPathExist
  , doesFileExist
  , doesDirectoryExist

  , getSearchPath
  , findExecutable
  , findExecutables
  , findExecutablesInDirectories
  , findFile
  , findFiles
  , findFileWith
  , findFilesWith
  , exeExtension

--  , createFileLink
--  , createDirectoryLink
--  , removeDirectoryLink
--  , pathIsSymbolicLink
--  , getSymbolicLinkTarget

  , Permissions(..)
  , emptyPermissions
  , setOwnerReadable
  , setOwnerWritable
  , setOwnerExecutable
  , setOwnerSearchable

  , getPermissions
  , setPermissions
  , copyPermissions

--  , getAccessTime
--  , getModificationTime
--  , setAccessTime
--  , setModificationTime

--  , isSymbolicLink
  ) where
import qualified Prelude(); import MiniPrelude
import Data.Int.Int64
import Control.Exception(bracket, catch, IOException)
import Control.Monad(when, filterM)
import Data.Bits
import Data.Char(isLetter, toLower)
import Data.Integer
import Data.List(intercalate, splitWith)
import Data.Maybe(listToMaybe)
import Foreign.C.Error
import Foreign.C.String
import Foreign.Marshal.Alloc
import Foreign.Ptr
import System.IO
import System.IO.Error(ioError)
import System.Environment

data DIR
data Dirent

foreign import ccall "remove"   c_remove   :: CString -> IO Int
foreign import ccall "opendir"  c_opendir  :: CString -> IO (Ptr DIR)
foreign import ccall "closedir" c_closedir :: Ptr DIR -> IO Int
foreign import ccall "readdir"  c_readdir  :: Ptr DIR -> IO (Ptr Dirent)
foreign import ccall "c_d_name" c_d_name   :: Ptr Dirent -> IO CString
foreign import ccall "chdir"    c_chdir    :: CString -> IO Int
foreign import ccall "mkdir"    c_mkdir    :: CString -> Int -> IO Int
foreign import ccall "getcwd"   c_getcwd   :: CString -> Int -> IO CString
foreign import ccall "get_permissions"   c_getPermissions   :: CString -> IO Int
foreign import ccall "set_permissions"   c_setPermissions   :: CString -> Int -> IO Int
foreign import ccall "get_file_size"     c_getFileSize      :: CString -> IO Int64
foreign import ccall "rmdir"             c_rmdir            :: CString -> IO Int
foreign import ccall "rename_path"       c_renamePath       :: CString -> CString -> Int -> IO Int
foreign import ccall "canon_path"        c_canonPath        :: CString -> IO CString


-- XXX Use Foreign.C.Error

-- OK on Windows
removeFile :: FilePath -> IO ()
removeFile fn = throwErrnoIfMinus1_ "removeFile" $ withCAString fn c_remove

-- OK on Windows
removeDirectory :: FilePath -> IO ()
removeDirectory d = throwErrnoIfMinus1_ "removeDirectory" $ withCAString d c_rmdir

removeDirectoryRecursive :: FilePath -> IO ()
removeDirectoryRecursive d = do
  ds <- listDirectory d                  -- throws if d is not a directory
  mapM_ removeRec [ d </> x | x <- ds ]
  removeDirectory d
  where
    removeRec p = do
      isDir <- doesDirectoryExist p
      if isDir then removeDirectoryRecursive p else removeFile p

-- Removes the path whatever it is, ignoring all IO errors.
removePathForcibly :: FilePath -> IO ()
removePathForcibly p = rmRec p `catch` \ (_ :: IOException) -> return ()
  where
    rmRec q = do
      isDir <- doesDirectoryExist q
      if isDir
        then do
          ds <- listDirectory q
          mapM_ (rmRec . (q </>)) ds
          removeDirectory q
        else removeFile q                -- throws if it does not exist

-- Like POSIX rename(2); on Windows 'replace' allows overwriting an
-- existing file (as POSIX does).
renameWithPath :: FilePath -> FilePath -> Bool -> IO ()
renameWithPath old new replace =
  throwErrnoIfMinus1_ "renamePath" $
    withCAString old $ \ co -> withCAString new $ \ cn -> c_renamePath co cn (if replace then 1 else 0)

-- If 'new' exists it is replaced, as with POSIX rename(2).
renameFile :: FilePath -> FilePath -> IO ()
renameFile old new = renameWithPath old new True

-- Renaming onto an existing non-empty directory is an error, as with
-- POSIX rename(2).
renameDirectory :: FilePath -> FilePath -> IO ()
renameDirectory old new = renameWithPath old new False

renamePath :: FilePath -> FilePath -> IO ()
renamePath old new = renameWithPath old new True

-- OK on Windows
doesFileExist :: FilePath -> IO Bool
doesFileExist fn = do
  mh <- openFileM fn ReadMode
  case mh of
    Nothing -> return False
    Just h  -> do { hClose h; return True }

doesPathExist :: FilePath -> IO Bool
doesPathExist p = do
  isFile <- doesFileExist p
  if isFile then return True else doesDirectoryExist p

-- Uses emulation in windows/extra.c
doesDirectoryExist :: FilePath -> IO Bool
doesDirectoryExist fn = withCAString fn $ \ cfn -> do
  dp <- c_opendir cfn
  if dp == nullPtr then
    return False
   else do
    c_closedir dp
    return True

-- Uses emulation in windows/extra.c
getDirectoryContents :: FilePath -> IO [String]
getDirectoryContents fn = withCAString fn $ \ cfn -> do
  dp <- throwErrnoIfNull "getDirectoryContents" $ c_opendir cfn
  let loop r = do
        de <- c_readdir dp
        if de == nullPtr then do
          c_closedir dp
          return $ reverse r
         else do
          sp <- c_d_name de
          s <- peekCAString sp
          loop (s:r)
  loop []

listDirectory :: FilePath -> IO [String]
listDirectory d = filter (\ n -> n /= "." && n /= "..") <$> getDirectoryContents d

-- OK on Windows
setCurrentDirectory :: FilePath -> IO ()
setCurrentDirectory d = throwErrnoIfMinus1_ "setCurrentDirectory" $ withCAString d c_chdir

-- OK on Windows
getCurrentDirectory :: IO FilePath
getCurrentDirectory = do
  let len = 10000
  allocaBytes len $ \ p -> do
    cwd <- throwErrnoIfNull "getCurrentDirectory" $ c_getcwd p len -- can return NULL if buffer to small
    peekCAString cwd

withCurrentDirectory :: FilePath -> IO a -> IO a
withCurrentDirectory dir io =
  bracket getCurrentDirectory setCurrentDirectory $ \ _ -> do
    setCurrentDirectory dir
    io

-- OK on Windows???
createDirectory :: FilePath -> IO ()
createDirectory d = throwErrnoIfMinus1_ "createDirectory" $ withCAString d $ \ s -> c_mkdir s 0o775       -- rwxrwxr-x

-- As in GHC's directory package: an existing directory is not an error,
-- anything else that makes mkdir fail is.  With parents, try the path
-- itself first and only create the parent when mkdir says it is missing,
-- so existing ancestors are never touched.  (Unlike GHC, a dangling
-- symlink at the path is an error.)
createDirectoryIfMissing :: Bool -> FilePath -> IO ()
createDirectoryIfMissing _ "" = return ()             -- as GHC does
createDirectoryIfMissing parents d = do
  res <- withCAString d $ \ s -> do
    r <- c_mkdir s 0o775                              -- rwxrwxr-x
    if r == -1 then Just <$> getErrno else return Nothing
  case res of
    Nothing -> return ()
    Just errno -> do
      let parent = parentDirectory d
      if parents && errno == eNOENT && not (null parent) then do
        createDirectoryIfMissing True parent
        createDirectoryIfMissing False d
      else do
        -- Some systems report a permission error for an existing directory.
        -- Only EEXIST proves that the path exists, so only then may an
        -- unopenable path count as a directory.
        isDir <- if errno == eEXIST then isDirectory True d
                 else if errno `elem` [eACCES, ePERM, eROFS] then isDirectory False d
                 else return False
        unless isDir $
          ioError (errnoToIOError "createDirectoryIfMissing" errno Nothing (Just d))

-- Is the path a directory?  An unreadable directory (e.g., mode --x)
-- cannot be opened; with exists = True the path is known to exist, and
-- EACCES then means it is such a directory.
isDirectory :: Bool -> FilePath -> IO Bool
isDirectory exists fn = withCAString fn $ \ cfn -> do
  dp <- c_opendir cfn
  if dp == nullPtr then do
    errno <- getErrno
    return (exists && errno == eACCES)
  else do
    _ <- c_closedir dp
    return True

-- The path with its last component (and any trailing separators) removed.
-- "" when there is no parent left to create.
parentDirectory :: FilePath -> FilePath
parentDirectory =
  reverse . dropWhile isPathSeparator . dropWhile (not . isPathSeparator) . dropWhile isPathSeparator . reverse

isPathSeparator :: Char -> Bool
isPathSeparator c = c == '/' || _isWindows && c == '\\'

copyFile :: FilePath -> FilePath -> IO ()
copyFile src dst = do
  hsrc <- openBinaryFile src ReadMode
  hdst <- openBinaryFile dst WriteMode
  file <- hGetContents hsrc  -- this also closes the file
  hPutStr hdst file
  hClose hdst

getHomeDirectory :: IO FilePath
getHomeDirectory =
  if _isWindows then do
    mhome <- lookupEnv "USERPROFILE"
    case mhome of
      Just home -> return home
      Nothing -> do
        drive <- getEnv "HOMEDRIVE"
        path <- getEnv "HOMEPATH"
        return $ drive ++ "\\" ++ path
  else
    getEnv "HOME"

getTemporaryDirectory :: IO FilePath
getTemporaryDirectory =
  if _isWindows then
    tmp "TMP"    $ tmp "TEMP" $ tmp "USERPROFILE" $ return "C:\\Windows\\Temp"
  else
    tmp "TMPDIR" $ tmp "TNP"  $ tmp "TEMP"        $ return "/tmp"
  where tmp :: String -> IO String -> IO String
        tmp e els = maybe els return =<< lookupEnv e

data Permissions
  = Permissions
  { readable :: Bool
  , writable :: Bool
  , executable :: Bool
  , searchable :: Bool
  } deriving (Eq, Ord, Show)

emptyPermissions :: Permissions
emptyPermissions = Permissions {
                       readable   = False,
                       writable   = False,
                       executable = False,
                       searchable = False
                   }

setOwnerReadable :: Bool -> Permissions -> Permissions
setOwnerReadable b p = p { readable = b }

setOwnerWritable :: Bool -> Permissions -> Permissions
setOwnerWritable b p = p { writable = b }

setOwnerExecutable :: Bool -> Permissions -> Permissions
setOwnerExecutable b p = p { executable = b }

setOwnerSearchable :: Bool -> Permissions -> Permissions
setOwnerSearchable b p = p { searchable = b }

getPermissions :: FilePath -> IO Permissions
getPermissions fp = withCAString fp $ \ cp -> do
  p <- throwErrnoIfMinus1 "getPermissions" $ c_getPermissions cp
  return Permissions { readable   = (p .&. 4) /= 0
                     , writable   = (p .&. 2) /= 0
                     , executable = (p .&. 1) /= 0
                     , searchable = (p .&. 8) /= 0 }

setPermissions :: FilePath -> Permissions -> IO ()
setPermissions fp p = throwErrnoIfMinus1_ "setPermissions" $ withCAString fp $ \ cp -> c_setPermissions cp ip
  where ip = b readable 4 .|. b writable 2 .|. b executable 1 .|. b searchable 8
        b sel x = if sel p then x else 0

copyPermissions :: FilePath -> FilePath -> IO ()
copyPermissions src dst = getPermissions src >>= setPermissions dst

getFileSize :: FilePath -> IO Integer
getFileSize fp = toInteger <$> withCAString fp (throwErrnoIfMinus1 "getFileSize" . c_getFileSize)

-- Resolves symlinks and makes the path absolute, like realpath(3).
-- For a path that does not exist (or if the call fails) it falls back
-- to a lexically absolutized and normalised path, as GHC's version
-- works on non-existent paths as well.
canonicalizePath :: FilePath -> IO FilePath
canonicalizePath p = withCAString p $ \ cp -> do
  r <- c_canonPath cp
  if r == nullPtr then
    makeAbsolute p
   else do
    s <- peekCAString r
    free r
    return s

-- Makes the path absolute by prepending the current directory to a
-- relative path; does not resolve symlinks or check for existence.
makeAbsolute :: FilePath -> IO FilePath
makeAbsolute p = do
  ap <- if isAbsolute p then return p else (</> p) <$> getCurrentDirectory
  return (normalise ap)

makeRelativeToCurrentDirectory :: FilePath -> IO FilePath
makeRelativeToCurrentDirectory p = (`makeRelative` p) <$> getCurrentDirectory

-- The directories searched for executables, as in GHC's directory
-- package.  Empty components search the current directory on Unix.
getSearchPath :: IO [FilePath]
getSearchPath = splitSearchPath <$> getEnv "PATH"

splitSearchPath :: FilePath -> [FilePath]
splitSearchPath s
  | _isWindows = filter (not . null) (splitWith (== ';') s)
  | otherwise  = map (\ p -> if null p then "." else p) (splitWith (== ':') s)

findExecutable :: FilePath -> IO (Maybe FilePath)
findExecutable f = listToMaybe <$> findExecutables f

findExecutables :: FilePath -> IO [FilePath]
findExecutables f = do
  ds <- getSearchPath
  findExecutablesInDirectories ds f

-- On Windows, executables also get the ".exe" extension appended when
-- the name has no extension.
findExecutablesInDirectories :: [FilePath] -> FilePath -> IO [FilePath]
findExecutablesInDirectories ds f = findFilesWith isExecutable ds (addExe f)
  where addExe n | _isWindows && null (takeExtension n) = n ++ '.' : exeExt
                 | otherwise = n
        isExecutable p =
          if _isWindows then
            return True
           else
            (executable <$> getPermissions p) `catch` \ (_ :: IOException) -> return False

findFile :: [FilePath] -> FilePath -> IO (Maybe FilePath)
findFile ds f = findFileWith doesFileExist ds f

findFiles :: [FilePath] -> FilePath -> IO [FilePath]
findFiles ds f = findFilesWith (\ _ -> return True) ds f

findFileWith :: (FilePath -> IO Bool) -> [FilePath] -> FilePath -> IO (Maybe FilePath)
findFileWith p ds f = listToMaybe <$> findFilesWith p ds f

-- As in GHC's directory package: the predicate is applied to the full
-- path of files that exist, and the full paths of the files that
-- satisfy it are returned.
findFilesWith :: (FilePath -> IO Bool) -> [FilePath] -> FilePath -> IO [FilePath]
findFilesWith p ds f = filterM ok ds >>= return . map (</> f)
  where ok d = do
          let path = d </> f
          isFile <- doesFileExist path
          if isFile then p path else return False

-- The extension appended to executables, as in GHC's directory package.
exeExtension :: IO String
exeExtension = return exeExt

exeExt :: String
exeExt = if _isWindows then "exe" else ""

--
-- Internal path manipulation; a small subset of the filepath package.
--

pathSeparator :: Char
pathSeparator = if _isWindows then '\\' else '/'

infixr 5 </>
(</>) :: FilePath -> FilePath -> FilePath
a </> b
  | null a = b
  | null b = a
  | isAbsolute b = b
  | isPathSeparator (last a) = a ++ b
  | otherwise = a ++ pathSeparator : b

isAbsolute :: FilePath -> Bool
isAbsolute (c : _) | isPathSeparator c = True
isAbsolute p@(_ : ':' : r)
  | _isWindows, c : _ <- p, isLetter c, sep : _ <- r = isPathSeparator sep
  | _isWindows, c : _ <- p, isLetter c, null r = False
isAbsolute _ = False

-- Lexical normalisation: makes separators uniform, collapses repeated
-- separators, and removes "." components.  ".." components are kept.
normalise :: FilePath -> FilePath
normalise p =
  let p1 = if _isWindows then p else map (\ c -> if c == '\\' then '/' else c) p
      (lead, body) = span isPathSeparator p1
      lead' = if _isWindows then lead else take 1 lead
      comps = filter (\ s -> s /= "." && s /= "") (splitWith isPathSeparator body)
      trail = if null comps then "" else if isPathSeparator (last body) then [pathSeparator] else ""
  in lead' ++ intercalate [pathSeparator] comps ++ trail

-- Make 'p' relative to 'root' when it has 'root' as a prefix.
makeRelative :: FilePath -> FilePath -> FilePath
makeRelative root p
  | not (isAbsolute p) = p
  | _isWindows, driveOf p /= driveOf root = p
  | otherwise =
      let cs = pathComponents (normalise p)
          rs = pathComponents (normalise root)
          eq = if _isWindows then \ a b -> map toLower a == map toLower b else (==)
          n = length (takeWhile id (zipWith eq cs rs))
          rel = intercalate [pathSeparator] (replicate (length rs - n) ".." ++ drop n cs)
      in if null rel then "." else rel

-- The drive part of a Windows path ("c" for "c:\x"), "" elsewhere.
driveOf :: FilePath -> String
driveOf p
  | _isWindows, (d, ':' : _) <- span isLetter p = map toLower d
  | otherwise = ""

pathComponents :: FilePath -> [FilePath]
pathComponents p =
  case span isLetter p of
    (d, ':' : r) | _isWindows -> withRest r
    _ -> withRest p
  where withRest r = filter (\ s -> s /= "." && s /= "") (splitWith isPathSeparator r)

takeExtension :: FilePath -> String
takeExtension n =
  case break (== '.') (reverse n) of
    (_, "") -> ""
    (r, '.' : _) -> '.' : reverse r

