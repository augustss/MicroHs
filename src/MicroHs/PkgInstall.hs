-- Copyright 2023-2026 Lennart Augustsson
-- See LICENSE file for full license.
module MicroHs.PkgInstall(
  IndexEntry(..),
  splitNameVer,
  findAllPackages,
  installPackageArg,
  installInteractive,
  listRemotePackages,
  ) where
import qualified Prelude(); import MHSPrelude
import Control.Monad
import qualified Data.ByteString.Char8 as BS
import Data.Char
import Data.List
import Data.Maybe
import MicroHs.Compile(mhsVersion, moduleToFile, packageDir, packageSuffix, packageTxtSuffix)
import MicroHs.Error(mhsError)
import MicroHs.Flags
import MicroHs.Ident(unIdent)
import MicroHs.Lex(readInt)
import MicroHs.Package
import MicroHs.TypeCheck(tModuleName)
import System.Cmd
import System.Directory
import System.Environment
import System.Exit
import System.FilePath
import System.IO
import System.IO.Serialize

defaultPkgRepoUrl :: String
defaultPkgRepoUrl = "https://augustss.github.io/MicroHs-packages"

data IndexEntry = IndexEntry {
  ieFile :: String,    -- e.g. "containers-0.8.1.pkg"
  ieId   :: String,    -- e.g. "containers-0.8.1"
  ieName :: String,    -- e.g. "containers"
  ieDeps :: [String],  -- e.g. ["base-0.18.6.0"]
  ieHasC :: Bool       -- True if package needs sidecar files (cbits/include/jsbits/data) not carried in .pkg
  }

splitNameVerMaybe :: String -> Maybe (String, Version)
splitNameVerMaybe s =
  case span (\ c -> isDigit c || c == '.') (reverse s) of
    (rver, '-':rname) | not (null is) -> Just (reverse rname, makeVersion is)
      where is = readVersion (reverse rver)
    _ -> Nothing
  where
    readVersion = map readInt . words . map (\ c -> if c == '.' then ' ' else c)

splitNameVer :: String -> (String, Version)
splitNameVer s =
  fromMaybe (mhsError $ "package name not of the form name-version:" ++ show s) (splitNameVerMaybe s)

pkgIdStr :: Package -> String
pkgIdStr pkg = unIdent (pkgName pkg) ++ "-" ++ showVersion (pkgVersion pkg)

isUrl :: String -> Bool
isUrl s = "http://" `isPrefixOf` s || "https://" `isPrefixOf` s

getPkgRepoUrl :: Flags -> IO String
getPkgRepoUrl flags = do
  menv <- lookupEnv "MHSPKGURL"
  let base =
        case menv of
          Just s | not (null s) -> s
          _ -> fromMaybe defaultPkgRepoUrl (lookup "mhs" (config flags) >>= lookup "packageRepoUrl")
  return $ dropWhileEnd (== '/') base

withTempPath :: String -> (FilePath -> IO a) -> IO a
withTempPath tmpl act = do
  (fn, h) <- openTmpFile tmpl
  hClose h
  res <- try (act fn)
  catch (removeFile fn) (\ (_ :: SomeException) -> return ())
  case res of
    Left (e :: SomeException) -> throw e
    Right x -> return x

fetchToFile :: Flags -> String -> FilePath -> IO ()
fetchToFile flags url dst = do
  when (verbosityGT flags (-1)) $ do
    putStrLn $ "Fetching " ++ url
    hFlush stdout
  rc <- mhsFetchURL url dst
  case rc of
    0  -> return ()
    -1 -> do
      ec <- rawSystem "curl" ["-fsSL", "-o", dst, url]
      case ec of
        ExitSuccess   -> return ()
        ExitFailure c -> mhsError $ "Failed to fetch " ++ url ++ " (curl exited with code " ++ show c ++ ")"
    -2 -> mhsError $ "Failed to fetch " ++ url ++ " (network error)"
    st -> mhsError $ "Failed to fetch " ++ url ++ " (HTTP status " ++ show st ++ ")"

fetchPkgIndex :: Flags -> IO [IndexEntry]
fetchPkgIndex flags = do
  repo <- getPkgRepoUrl flags
  let idxUrl = repo ++ "/" ++ mhsVersion ++ "/index.txt"
  txt <- withTempPath "mhsidx.txt" $ \ tmp -> do
    res <- try (fetchToFile flags idxUrl tmp)
    case res of
      Left (_ :: SomeException) ->
        mhsError $ "Cannot fetch package index for mhs-" ++ mhsVersion ++ " from " ++ idxUrl
      Right () -> do
        s <- readFile tmp
        seq (length s) (return s)
  return $ parseIndex txt

parseIndex :: String -> [IndexEntry]
parseIndex = mapMaybe parseLine . lines
  where
    parseLine s =
      case words s of
        fn : rest | Just pid <- stripSuffix packageSuffix fn
                  , Just (nm, _) <- splitNameVerMaybe pid ->
          let (flags, deps) = partition ("+" `isPrefixOf`) rest
          in  Just IndexEntry{ ieFile = fn, ieId = pid, ieName = nm
                             , ieDeps = deps, ieHasC = "+c" `elem` flags }
        _ -> Nothing

listDirPackages :: FilePath -> IO [String]
listDirPackages dir = do
  let pdir = dir </> packageDir
  ok <- doesDirectoryExist pdir
  if ok then do
    files <- getDirectoryContents pdir
    return [ b | f <- files, Just b <- [stripSuffix packageSuffix f] ]
   else
    return []

findAllPackages :: Flags -> IO [(FilePath, [String])]
findAllPackages flags = mapM list (pkgPaths flags)
  where
    list dir = do
      pkgs <- listDirPackages dir
      return (dir </> packageDir, pkgs)

getAvailablePkgIds :: Flags -> [Package] -> FilePath -> IO [String]
getAvailablePkgIds flags loadedPkgs dir = do
  diskPkgs <- concatMap snd <$> findAllPackages flags
  dirPkgs  <- listDirPackages dir
  let loadedIds = map pkgIdStr loadedPkgs
  return $ nub (diskPkgs ++ dirPkgs ++ loadedIds)

isWritablePkgDir :: FilePath -> IO Bool
isWritablePkgDir dir =
  catch (do
    let pdir = dir </> packageDir
    createDirectoryIfMissing True pdir
    let probe = pdir </> ".mhs-write-test"
    h <- openBinaryFile probe WriteMode
    hClose h
    removeFile probe
    return True)
    (\ (_ :: SomeException) -> return False)

resolveInstallDir :: Flags -> Maybe FilePath -> IO FilePath
resolveInstallDir _ (Just dir) = return dir
resolveInstallDir flags Nothing =
  case pkgPaths flags of
    []  -> mhsError "pkgPaths is empty"
    [d] -> return d
    ds@(d0:_) -> findWritable ds
      where
        findWritable [] = return d0
        findWritable (d:rest) = do
          ok <- isWritablePkgDir d
          if ok then return d else findWritable rest

writeInstalledPackage :: Flags -> String -> Package -> FilePath -> FilePath -> IO ()
writeInstalledPackage flags label pkg pkgfn dir = do
  when (verbosityGT flags (-1)) $ do
    putStrLn $ "Installing package " ++ label ++ " in " ++ dir
    hFlush stdout
  let pdir = dir </> packageDir
      pkgout = pkgIdStr pkg <.> packageSuffix
  createDirectoryIfMissing True pdir
  copyFileBS pkgfn (pdir </> pkgout)
  let mk tm = do
        let fn = dir </> moduleToFile (tModuleName tm) <.> packageTxtSuffix
            dn = takeDirectory fn
        when (verbosityGT flags 2) $
          putStrLn $ "create " ++ fn
        createDirectoryIfMissing True dn
        writeFile fn pkgout
  mapM_ mk (pkgExported pkg)

installLocalFile :: Flags -> Maybe FilePath -> FilePath -> IO ()
installLocalFile flags mdir pkgfn = do
  dir <- resolveInstallDir flags mdir
  pkg <- readSerialized pkgfn
  writeInstalledPackage flags pkgfn pkg pkgfn dir

installFromUrl :: Flags -> [Package] -> Maybe FilePath -> String -> IO ()
installFromUrl flags loadedPkgs mdir url = do
  dir <- resolveInstallDir flags mdir
  withTempPath "mhspkg.pkg" $ \ tmp -> do
    fetchToFile flags url tmp
    pkg <- readSerialized tmp
    when (pkgCompiler pkg /= mhsVersion) $
      mhsError $ "Package compiler version mismatch: url=" ++ url ++
                 ", package=" ++ pkgCompiler pkg ++ ", compiler=" ++ mhsVersion
    avail <- getAvailablePkgIds flags loadedPkgs dir
    let depIds = [ unIdent pid ++ "-" ++ showVersion pver | (pid, pver) <- pkgDepends pkg ]
        missing = filter (`notElem` avail) depIds
    unless (null missing) $
      mhsError $ "Cannot install " ++ pkgIdStr pkg ++ ": missing dependencies: " ++ unwords missing
    writeInstalledPackage flags (pkgIdStr pkg) pkg tmp dir

lookupIndex :: [IndexEntry] -> String -> IndexEntry
lookupIndex entries spec =
  case filter (\ e -> ieId e == spec || ieFile e == spec) entries of
    [e] -> e
    es@(_:_:_) -> mhsError $ "Ambiguous package: " ++ spec ++ " (" ++ unwords (map ieId es) ++ ")"
    [] ->
      case filter ((== spec) . ieName) entries of
        [e] -> e
        es@(_:_:_) -> mhsError $ "Ambiguous package: " ++ spec ++ " (" ++ unwords (map ieId es) ++ ")"
        [] ->
          let low = map toLower spec
              suggs = filter (\ e -> map toLower (ieName e) == low || map toLower (ieId e) == low) entries
          in  if null suggs then
                mhsError $ "Package not found in index: " ++ spec
              else
                mhsError $ "Package not found in index: " ++ spec ++
                           " (did you mean " ++ unwords (map ieName suggs) ++ "?)"

-- Return transitive dependencies in dependency-first order (ending with root),
-- along with any dependency IDs missing from the index.
resolveDeps :: [IndexEntry] -> IndexEntry -> ([IndexEntry], [String])
resolveDeps entries root =
  let (_, acc, miss) = go [] [] [] root
  in  (reverse acc, nub (reverse miss))
  where
    byId = [ (ieId e, e) | e <- entries ]
    go seen acc miss e
      | ieId e `elem` seen = (seen, acc, miss)
      | otherwise =
          let seen1 = ieId e : seen
              step (s, a, m) depId =
                case lookup depId byId of
                  Just d  -> go s a m d
                  Nothing -> (s, a, depId : m)
              (seen2, acc2, miss2) = foldl step (seen1, acc, miss) (ieDeps e)
          in  (seen2, e : acc2, miss2)

installFromRepo :: Flags -> [Package] -> Maybe FilePath -> Maybe [IndexEntry] -> String -> IO [IndexEntry]
installFromRepo flags loadedPkgs mdir mindex spec = do
  entries <- maybe (fetchPkgIndex flags) return mindex
  let target = lookupIndex entries spec
  dir <- resolveInstallDir flags mdir
  avail <- getAvailablePkgIds flags loadedPkgs dir
  let (plan, unindexed) = resolveDeps entries target
      missingUnindexed = filter (`notElem` avail) unindexed
  unless (null missingUnindexed) $
    mhsError $ "Cannot install " ++ ieId target ++ ": missing dependencies not in index: " ++ unwords missingUnindexed
  let need e
        | ieId e == ieId target = isJust mdir || ieId e `notElem` avail
        | otherwise             = ieId e `notElem` avail
      toInstall = filter need plan
      needC = filter ieHasC toInstall
  -- TODO: We should really zip up the extra files (cbits, include, etc.) that
  -- mcabal installs for a package and download/unpack those alongside the .pkg
  -- file as well. That will not help for the interactive :install command,
  -- but it will help for compiled code.
  unless (null needC) $
    mhsError $ "Cannot install " ++ ieId target ++ ": " ++
               unwords (map ieId needC) ++
               " requires C/native files not included in prebuilt .pkg files; install with mcabal instead"
  if null toInstall then
    when (verbosityGT flags (-1)) $
      putStrLn $ "Package " ++ ieId target ++ " is already installed"
   else do
    repo <- getPkgRepoUrl flags
    let fetchAndInstall e = do
          let url = repo ++ "/" ++ mhsVersion ++ "/" ++ ieFile e
          withTempPath "mhspkg.pkg" $ \ tmp -> do
            fetchToFile flags url tmp
            pkg <- readSerialized tmp
            when (pkgCompiler pkg /= mhsVersion) $
              mhsError $ "Package compiler version mismatch: url=" ++ url ++
                         ", package=" ++ pkgCompiler pkg ++ ", compiler=" ++ mhsVersion
            writeInstalledPackage flags (ieId e) pkg tmp dir
    mapM_ fetchAndInstall toInstall
  return entries

-- Install a package given a CLI/REPL argument.
-- When allowBare is True (interactive :install), a bare package name that does
-- not refer to an existing local file or path is treated as mhs:<arg>.
installPackageArg :: Flags -> [Package] -> Bool -> Maybe FilePath -> Maybe [IndexEntry] -> String -> IO (Maybe [IndexEntry])
installPackageArg flags loadedPkgs allowBare mdir mindex arg
  | isUrl arg = do
      installFromUrl flags loadedPkgs mdir arg
      return mindex
  | Just spec <- stripPrefix "mhs:" arg =
      Just <$> installFromRepo flags loadedPkgs mdir mindex spec
  | allowBare = do
      exists <- doesFileExist arg
      if exists || packageSuffix `isSuffixOf` arg || '/' `elem` arg || '\\' `elem` arg then do
        installLocalFile flags mdir arg
        return mindex
       else
        Just <$> installFromRepo flags loadedPkgs mdir mindex arg
  | otherwise = do
      installLocalFile flags mdir arg
      return mindex

installInteractive :: Flags -> [Package] -> Maybe [IndexEntry] -> String -> IO (Maybe [IndexEntry])
installInteractive flags loadedPkgs mindex line =
  let arg = dropWhileEnd isSpace (dropWhile isSpace line)
  in  if null arg then
        Just <$> listRemotePackages flags mindex
      else do
        exists <- doesFileExist arg
        if exists then
          installPackageArg flags loadedPkgs True Nothing mindex arg
        else
          foldM (installPackageArg flags loadedPkgs True Nothing) mindex (words arg)

listRemotePackages :: Flags -> Maybe [IndexEntry] -> IO [IndexEntry]
listRemotePackages flags mindex = do
  entries <- maybe (fetchPkgIndex flags) return mindex
  let label e = if ieHasC e then ieId e ++ " (C)" else ieId e
      names = sort (map label entries)
  putStrLn $ "Available packages for mhs-" ++ mhsVersion ++ " (" ++ show (length names) ++ "):"
  mapM_ putStrLn (formatColumns 78 names)
  return entries

-- Format sorted names into top-to-bottom aligned columns fitting within width.
formatColumns :: Int -> [String] -> [String]
formatColumns _ [] = []
formatColumns width xs =
  let n = length xs
      tryCols k =
        let nr = (n + k - 1) `div` k
            cs = takeCols nr xs
            ws = map (\ c -> maximum (map length c) + 2) cs
            total = sum ws - 2
        in  if k == 1 || total <= width then
              Just (cs, ws, nr)
            else
              Nothing
      takeCols _ [] = []
      takeCols r ys = let (a, b) = splitAt r ys in a : takeCols r b
      (cols, widths, nrows) = head $ mapMaybe tryCols [4, 3, 2, 1]
      padRight w s = s ++ replicate (w - length s) ' '
      cell col w r = if r < length col then padRight w (col !! r) else replicate w ' '
      fmtRow r = dropWhileEnd isSpace $ concat (zipWith (\ c w -> cell c w r) cols widths)
  in  map fmtRow [0 .. nrows - 1]

copyFileBS :: FilePath -> FilePath -> IO ()
copyFileBS src dst = BS.readFile src >>= BS.writeFile dst
