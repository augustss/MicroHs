-- Copyright 2023-2026 Lennart Augustsson
-- See LICENSE file for full license.
module MicroHs.Compile(
  compileCacheTop,
  compileModuleCached,
  compileModuleP,
  compileToCombinators,
  compileInteractive,
  compileMany,
  maybeSaveCache,
  getCached,
  validateCache,
  Cache, emptyCache, deleteFromCache, deleteBoot,
  moduleToFile,
  packageDir, packageSuffix, packageTxtSuffix,
  mhsVersion,
  getPaths,
  loadPkg,
  addPreludeImport,
  loadEmbedded,
  ) where
import qualified Prelude(); import MHSPrelude
import qualified Data.ByteString as BS
import Data.Char
import Data.List
import Data.Maybe
import System.Directory
import System.Environment
import System.FilePath
import System.IO
import System.IO.MD5
import System.IO.Serialize
import System.IO.TimeMilli
import System.Info(os, arch)
import System.Process
import MicroHs.Abstract
import MicroHs.Builtin
import MicroHs.CompileCache
import MicroHs.Desugar
import qualified MicroHs.Embed as Embed
import MicroHs.Error(mhsError, mhsErrorLoc)
import MicroHs.Exp
import MicroHs.Expr
import MicroHs.Flags
import MicroHs.Ident
import qualified MicroHs.IdentMap as M
import MicroHs.List
import MicroHs.Package
import MicroHs.Parse
import MicroHs.StateIO
import MicroHs.SymTab
import MicroHs.TCMonad(TCState)
import MicroHs.TypeCheck
import MicroHs.Version
import Mhs.Text.PrettyPrint.HughesPJLiteClass(prettyShow)

mhsVersion :: String
mhsVersion = showVersion version

type Time = Word

type CM a = StateIO Cache a

-----------------

-- Compile the module with the given name, starting with the given cache.
-- Return the "compiled module" and the resulting cache.
compileCacheTop :: Flags -> IdentModule -> Cache -> IO ((IdentModule, [(Ident, Exp)]), Symbols, Cache)
compileCacheTop flags mn ch = do
  res@((_, ds), _, _) <- compile flags mn ch
  dumpIf flags Dcombinator $
    putStrLn $ "combinators:\n" ++ showLDefs ds
  return res

compileMany :: Flags -> [IdentModule] -> Cache -> IO Cache
compileMany flags mns ach = do
  execStateIO (do mapM_ (loadEmbedPkg flags) Embed.packages
                  mapM_ (loadPkg flags) (preload flags)
                  loadDependencies flags
                  mapM_ (compileModuleCachedTop True flags ImpNormal) mns)
              ach

loadEmbedded :: Flags -> Cache -> IO Cache
loadEmbedded flags ach =
  execStateIO (do mapM_ (loadEmbedPkg flags) Embed.packages
                  loadDependencies flags) ach

getCached :: Flags -> IO Cache
getCached flags | not (readCache flags) = return emptyCache
getCached flags = do
  mcash <- loadCached mhsVersion (cacheName flags)
  case mcash of
    NoCacheFile ->
      return emptyCache
    OtherCompiler -> do
      when (verbosityGT flags 0) $
        putStrLn $ "Ignoring saved cache " ++ show (cacheName flags) ++ ", it was written by another compiler"
      return emptyCache
    LoadedCache cash -> do
      when (loading flags || verbosityGT flags 0) $
        putStrLn $ "Loading saved cache " ++ show (cacheName flags)
      validateCache flags cash

maybeSaveCache :: Flags -> Cache -> IO ()
maybeSaveCache flags cash =
  when (writeCache flags) $ do
    when (verbosityGT flags 0) $
      putStrLn $ "Saving cache " ++ show (cacheName flags)
    saveCache mhsVersion (cacheName flags) cash

-- Load the real modules for imported boot modules.
-- Doing so can result in more boot imports, so we recurse.
loadBoots :: Flags -> CM ()
loadBoots flags = do
  bs <- gets getBoots
  case bs of
    [] -> return ()
    bmn:_ -> do
      when (verbosityGT flags 0) $
        liftIO $ putStrLn $ "compiling used boot module " ++ showIdent bmn
      _ <- compileModuleCached flags ImpNormal bmn
      loadBoots flags

compile :: Flags -> IdentModule -> Cache -> IO ((IdentModule, [LDef]), Symbols, Cache)
compile flags nm ach = do
  let comp = do
        mapM_ (loadEmbedPkg flags) Embed.packages
        mapM_ (loadPkg flags) (preload flags)
        loadDependencies flags
        res <- compileModuleCachedTop True flags ImpNormal nm
        loadBoots flags
        loadDependencies flags
        return res
  ((cm, syms, t), ch) <- runStateIO comp ach
  when (verbosityGT flags 0) $
    putStrLn $ "total import time     " ++ padLeft 6 (show t) ++ "ms"
  return ((tModuleName cm, concatMap tBindingsOf $ cachedModules ch), syms, ch)

-- Compile a module for the interactive system
compileInteractive :: Flags -> EModule -> CM (TModule [LDef], Symbols, TCState)
compileInteractive flags mdl = do
  ((dmdl, syms, _, _, _), tcstate) <- compileModuleP flags ImpNormal mdl
  loadBoots flags
  loadDependencies flags
  return (dmdl, syms, tcstate)

-- Compile a module with the given name.
-- If the module has already been compiled, return the cached result.
-- If the module has not been compiled, first try to find a source file.
-- If there is no source file, try loading a package.
compileModuleCached :: Flags -> ImpType -> IdentModule -> CM (TModule [LDef], Symbols, Time)
compileModuleCached = compileModuleCachedTop False

-- As compileModuleCached, but isTop marks a module named on the command
-- line (as opposed to a transitive dependency).  Only top modules honor
-- the CLI -XNoImplicitPrelude flag; dependencies are always compiled
-- with the implicit Prelude, so a cold-cache build with the flag does
-- not break lib modules that use Prelude names without importing them.
compileModuleCachedTop :: Bool -> Flags -> ImpType -> IdentModule -> CM (TModule [LDef], Symbols, Time)
compileModuleCachedTop isTop flags impt mn = do
  cash <- get
  case lookupCache mn cash of
    Nothing ->
      case impt of
        ImpBoot ->
          case lookupBoot mn cash of
            Just tm -> do
              when (verbosityGT flags 1) $
                putStrLnInd $ "importing cached boot " ++ showIdent mn
              return (tm, noSymbols, 0)
            Nothing -> compileBootModule flags mn
        ImpNormal -> do
          when (verbosityGT flags 1) $ do
            ms <- gets getWorking
            putStrLnInd $ "[from " ++ head (map showIdent ms ++ ["-"]) ++ "]"
            putStrInd $ "importing " ++ showIdent mn
          mres <- liftIO (readModulePath flags "hs" mn)
          case mres of
            Nothing -> do
              (fn, res) <- findPkgModule flags mn
              liftIO $ when (verbosityGT flags 1) $ do
                when (verbosityGT flags 2) $
                  putStrLn $ " (" ++ show fn ++ ")"
                putStrLn ""
              return res
            Just (pathfn, file) -> do
              liftIO $ when (verbosityGT flags 1) $ do
                when (verbosityGT flags 2) $
                  putStrLn $ " (" ++ show pathfn ++ ")"
                putStrLn ""
              dumpIf flags Dpreproc $
                liftIO $ putStrLn $ "preprocessed:\n" ++ file
              compileModule isTop flags ImpNormal mn pathfn file
    Just tm -> do
      when (verbosityGT flags 1) $
        putStrLnInd $ "importing cached " ++ showIdent mn
      return (tm, noSymbols, 0)

putStrLnInd :: String -> CM ()
putStrLnInd msg = do
  ms <- gets getWorking
  liftIO $ putStrLn $ map (const ' ') ms ++ msg

putStrInd :: String -> CM ()
putStrInd msg = do
  ms <- gets getWorking
  liftIO $ putStr $ map (const ' ') ms ++ msg

noSymbols :: Symbols
noSymbols = (stEmpty, stEmpty)

compileBootModule :: Flags -> IdentModule -> CM (TModule [LDef], Symbols, Time)
compileBootModule flags mn = do
  when (verbosityGT flags 0) $
    putStrLnInd $ "importing boot " ++ showIdent mn
  mres <- liftIO (readModulePath flags ".hs-boot" mn)
  case mres of
    Nothing -> mhsError $ "boot module not found: " ++ showIdent mn
    Just (pathfn, file) -> do
      dumpIf flags Dpreproc $
        liftIO $ putStrLn $ "preprocessed:\n" ++ file
      compileModule False flags ImpBoot mn pathfn file

compileModule :: Bool -> Flags -> ImpType -> IdentModule -> FilePath -> String -> CM (TModule [LDef], Symbols, Time)
compileModule isTop flags impt mn pathfn file = do
  t1 <- liftIO getTimeMilli
  mchksum <- liftIO (md5File pathfn)  -- XXX there is a small gap between reading and computing the checksum.
  let chksum :: MD5CheckSum
      chksum = fromMaybe undefined mchksum
  when (verbosityGT flags 4) $
    liftIO $ putStrLn $ "parsing: " ++ pathfn
  let pmdl@(EModule mnn _ _) = parseDie pTop pathfn file
  -- Remember the module under the name from the parsed file.
  -- A boot module is remembered when it has been compiled, see below.
  when (impt == ImpNormal) $
    modify $ addWorking mnn
  t2 <- liftIO (seq pmdl getTimeMilli)
  dumpIf flags Dparse $
    liftIO $ putStrLn $ "parsed:\n" ++ prettyShow pmdl
  when (isNothing (getFileName mn) && mn /= mnn) $
    mhsErrorLoc (getSLoc mnn) $ "module name does not agree with file name: " ++ showIdent mn ++ " " ++ showIdent mnn
  -- Only honor CLI -XNoImplicitPrelude / -XImplicitPrelude here, and only
  -- for top (command-line) modules; do not enable NoImplicitPrelude from
  -- in-file LANGUAGE pragmas because Hackage ghc-compat (GHC.IO.Buffer)
  -- carries {-# LANGUAGE CPP, NoImplicitPrelude #-} without importing
  -- Prelude.  Dependencies always keep the implicit Prelude (see
  -- compileModuleCachedTop).
  let noImpPrel = isTop && noImplicitPrelude flags
  ((dmdl, syms, imported, tTCDesug, tImp), _) <- compileModuleP flags impt (addPreludeImport noImpPrel pmdl)

  t4 <- liftIO getTimeMilli
  cmdl <- liftIO $ evaluate $ compileToCombinators dmdl
  t5 <- liftIO getTimeMilli

  let tParse = t2 - t1
      tAbstract = t5 - t4
      tThis = tParse + tTCDesug + tAbstract

  dumpIf flags Ddesugar $
    liftIO $ putStrLn $ "desugared:\n" ++ showTModule showLDefs dmdl
  when (verbosityGT flags 0) $
    putStrLnInd $ "importing done " ++ showIdent mn ++ ", " ++ show tThis ++ "ms " ++
                  " (" ++ show tParse ++ " + " ++ show tTCDesug ++ " + " ++ show tAbstract ++ ")"
  when (loading flags && mn /= mkIdent "Interactive" && not (verbosityGT flags 0)) $
    liftIO $ putStrLn $ "loaded " ++ showIdent mn ++ " (" ++ pathfn ++ ")"

  case impt of
    ImpNormal -> modify $ workToDone (cmdl, map snd imported, chksum)
    ImpBoot   -> modify $ addBoot (cmdl, map snd imported, chksum)
  -- It is possible to do a GC with reductions (System.Mem.performGCWithReduction)
  -- here, after the first module has been compiled.  By then many CAFs and partial
  -- applications in the compiler have been evaluated, and the GC simplifies them.
  -- In a self-compile it saves about 0.5% of the instructions, which is too little
  -- to bother.
  return (cmdl, syms, tThis + tImp)

compileModuleP :: Flags -> ImpType -> EModule -> CM ((TModule [LDef], Symbols, [(ImpType, IdentModule)], Time, Time), TCState)
compileModuleP flags impt mdl@(EModule _ _ defs) = do
  -- liftIO $ putStrLn $ showEModule mdl
  -- liftIO $ putStrLn $ showEDefs defs
  let
    specs = [ s | Import s <- defs ]
    imported = [ (boot, m) | ImportSpec boot _ m _ _ <- specs ]
  (impMdls, _, tImps) <- unzip3 <$> mapM (uncurry $ compileModuleCached flags) imported

  t3 <- liftIO getTimeMilli
  glob <- gets getCacheTables
  let
    (tmdl, glob', syms, tcstate) = typeCheck flags glob impt (zip specs impMdls) mdl
  modify $ setCacheTables glob'
  dumpIf flags Dtypecheck $
    liftIO $ putStrLn $ "type checked:\n" ++ showTModule showEDefs tmdl ++ "-----\n"
  let
    dmdl = desugar flags tmdl
  t4 <- liftIO getTimeMilli

  let tThis = t4 - t3
      tImp = sum tImps

  return ((dmdl, syms, imported, tThis, tImp), tcstate)

compileToCombinators :: TModule [LDef] -> TModule [LDef]
compileToCombinators dmdl =
  let cmdl = setBindings dmdl [ (i, compileOpt e) | (i, e) <- tBindingsOf dmdl ]
  in seq (rnf cmdl) cmdl  -- This makes execution slower, but speeds up GC

-- Add implicit imports:
--   import Prelude
--   import Mhs.Builting as B@
-- No implicitr imports are added when
--   import qualified Prelude()
-- is present.
addPreludeImport :: Bool -> EModule -> EModule
addPreludeImport noImpPrel (EModule mn es ds) =
  EModule mn es ds'
  where ds' = ps' ++ nps
        (ps, nps) = partition isImportPrelude ds
        isImportPrelude (Import (ImportSpec _ _ i _ _)) = i == idPrelude
        isImportPrelude _ = False
        idPrelude = mkIdent "Prelude"
        iblt = Import $ ImportSpec ImpNormal True builtinMdlQ (Just builtinMdl) Nothing
        ps' =
          case ps of
            [] | noImpPrel -> [iblt]                                                     -- NoImplicitPrelude: only 'import Mhs.Builtin as B@'
               | otherwise -> [Import $ ImportSpec ImpNormal False idPrelude Nothing Nothing,  -- no Prelude imports, so add 'import Prelude'
                               iblt]                                                     -- and 'import Mhs.Builtin as B@'
            [Import (ImportSpec ImpNormal True _ Nothing (Just (False, [])))] -> []    -- exactly 'import qualified Prelude()', so import nothing
            _ -> iblt : ps                                                             -- keep the given Prelude imports, add Builtin

-------------------------------------------

validateCache :: Flags -> Cache -> IO Cache
validateCache flags acash = execStateIO (mapM_ (validate . fst) fdeps >> mapM_ (validateBoot . fst) bdeps) acash
  where
    fdeps = getImportDeps acash                           -- forwards dependencies (.hs)
    bdeps = getBootDeps acash                             -- forwards dependencies (.hs-boot)
    deps = invertGraph (fdeps ++ bdeps)                   -- backwards dependencies
    invalidate :: IdentModule -> CM ()
    invalidate mn = do
      cash <- get
      when (isJust (lookupCache mn cash) || isJust (lookupBoot mn cash)) $ do
        -- Still in the cache (or boots), so invalidate it and everything that imports it
        when (verbosityGT flags 1) $
          liftIO $ putStrLn $ "invalidate cached " ++ show mn
        modify (deleteBoot mn . deleteFromCache mn)
        mapM_ invalidate $ fromMaybe [] $ M.lookup mn deps
    samePath tm pathfn =
      let SLoc cachedPath _ _ = getSLoc (tModuleName tm)
      in  null cachedPath || normalise pathfn == normalise cachedPath
    validate :: IdentModule -> CM ()
    validate mn = do
      cash <- get
      case (lookupCache mn cash, lookupCacheChksum mn cash) of
        (Just tm, Just chksum) -> do
          mhdl <- liftIO $ findModulePath flags ".hs" mn
          case mhdl of
            Nothing ->
              -- Cannot find module, so invalidate it
              invalidate mn
            Just (pathfn, h) -> do
              cs <- liftIO $ md5Handle h
              liftIO $ hClose h
              when (cs /= chksum || not (samePath tm pathfn)) $
                -- bad checksum or different file path, invalidate module
                invalidate mn
        _ -> return () -- no longer in the cache, so just ignore.
    validateBoot :: IdentModule -> CM ()
    validateBoot mn = do
      cash <- get
      case (lookupBoot mn cash, lookupBootChksum mn cash) of
        (Just tm, Just chksum) -> do
          mhdl <- liftIO $ findModulePath flags ".hs-boot" mn
          case mhdl of
            Nothing ->
              invalidate mn
            Just (pathfn, h) -> do
              cs <- liftIO $ md5Handle h
              liftIO $ hClose h
              when (cs /= chksum || not (samePath tm pathfn)) $
                invalidate mn
        _ -> return ()

-- Take a graph in adjencency list form and reverse all the arrow.
-- Used to invert the import graph.
invertGraph :: [(IdentModule, [IdentModule])] -> M.Map [IdentModule]
invertGraph = foldr ins M.empty
  where
    ins :: (IdentModule, [IdentModule]) -> M.Map [IdentModule] -> M.Map [IdentModule]
    ins (m, ms) g = foldr (\ n -> M.insertWith (++) n [m]) g ms

------------------

-- Is the module name actually a file name?
getFileName :: IdentModule -> Maybe String
getFileName m | ".hs" `isSuffixOf` s || ".lhs" `isSuffixOf` s ||
                not (validModuleName s) = Just s
              | otherwise = Nothing
  where s = unIdent m

-- A hack to allow files that don't end in .hs
validModuleName :: String -> Bool
validModuleName (uc:s) = isUpper uc && all (\ c -> isAlphaNum c || c == '.' || c == '_' || c == '\'') s
validModuleName _ = False

readModulePath :: Flags -> String -> IdentModule -> IO (Maybe (FilePath, String))
readModulePath flags suf mn = do
  case getFileName mn of
    Just fn -> do
      mh <- openFileM fn ReadMode
      case mh of
        Nothing -> errorMessage (getSLoc mn) $ "File not found: " ++ show fn
        Just h  -> readRest fn . (if takeExtension fn `elem` [".lhs", ".lhs-boot"] then unlit fn else id) =<< hGetContents h
    _ -> do
      mh <- findModulePath flags suf mn
      case mh of
        Nothing -> do
          mhc <- findModulePath flags (suf ++ "c") mn  -- look for hsc file
          case mhc of
            Nothing -> do
              mhl <- findModulePath flags ("l" ++ suf) mn  -- look for lhs file
              case mhl of
                Nothing -> do
                  return Nothing
                Just (fn, h) -> readRest fn . unlit fn =<< hGetContents h
            Just (fn, _h) -> readRest fn =<< runHsc2hs flags fn
        Just (fn, h) -> readRest fn =<< hGetContents h
  where readRest :: FilePath -> String -> IO (Maybe (FilePath, String))
        readRest fn file = do
          file' <-
            if hasLangCPP file || doCPP flags then do
              runCPPString flags fn file
            else
              return file
          file'' <-
            if doF flags then
              case fPgm flags of
                Nothing -> error "-F without -pgmF"
                Just pgm -> runPreString flags pgm (fArgs flags) fn file'
            else
              return file'
          return (Just (fn, file''))

-- Check if the (already unlit) source text contains {-# LANGUAGE ... CPP ... #-}
hasLangCPP :: String -> Bool
hasLangCPP = scanTop . map toLower
  where
    isIdChar c = isAlphaNum c || c == '_'
    atEnd [] = True
    atEnd (c:_) = not (isIdChar c)
    skipSpace = dropWhile isSpace
    skipBlock :: Int -> String -> String
    skipBlock _ []           = []
    skipBlock n ('{':'-':cs) = skipBlock (n + 1) cs
    skipBlock 1 ('-':'}':cs) = cs
    skipBlock n ('-':'}':cs) = skipBlock (n - 1) cs
    skipBlock n (_:cs)       = skipBlock n cs
    skipPragma []               = []
    skipPragma ('#':'-':'}':cs) = cs
    skipPragma (_:cs)           = skipPragma cs
    scanPragma [] = False
    scanPragma ('#':'-':'}':cs) = scanTop cs
    scanPragma (c:cs)
      | isSpace c || c == ',' =
          case dropWhile (\ x -> isSpace x || x == ',') cs of
            'c':'p':'p':rest | atEnd rest -> True
            rest -> scanPragma rest
      | otherwise = scanPragma cs
    scanTop [] = False
    scanTop ('{':'-':'#':cs) =
      case skipSpace cs of
        'l':'a':'n':'g':'u':'a':'g':'e':rest@(c':_) | isSpace c' -> scanPragma rest
        rest -> scanTop (skipPragma rest)
    scanTop ('{':'-':cs) = scanTop (skipBlock 1 cs)
    scanTop ('-':'-':cs) = scanTop (dropWhile (/= '\n') cs)
    scanTop (c:cs)
      | isSpace c = scanTop cs
      | otherwise = False

moduleToFile :: IdentModule -> FilePath
moduleToFile mn = map (\ c -> if c == '.' then pathSeparator else c) (unIdent mn)

-- Find a source module in the source search path.
findModulePath :: Flags -> String -> IdentModule -> IO (Maybe (FilePath, Handle))
findModulePath flags suf mn = do
  let
    fn = moduleToFile mn <.> suf
  openFilePath (srcPaths flags) fn

openFilePath :: [FilePath] -> FilePath -> IO (Maybe (FilePath, Handle))
openFilePath = openFilePath' openFileM

openBinaryFilePath :: [FilePath] -> FilePath -> IO (Maybe (FilePath, Handle))
openBinaryFilePath = openFilePath' openBinaryFileM

openFilePath' :: (FilePath -> IOMode -> IO (Maybe Handle)) -> [FilePath] -> FilePath -> IO (Maybe (FilePath, Handle))
openFilePath' openM adirs fileName =
  case adirs of
    [] -> return Nothing
    dir:dirs -> do
      let
        path = dir </> fileName
      mh <- openM path ReadMode
      case mh of
        Nothing -> openFilePath' openM dirs fileName -- If opening failed, try the next directory
        Just hdl -> return (Just (path, hdl))

runCPPString :: Flags -> FilePath -> String -> IO String
runCPPString flags fn ifile = do
  (fni, hi) <- openTmpFile "mhsin.hs"
  hClose hi
  writeFile fni $ "#line 1 \"" ++ fn ++ "\"\n" ++ ifile
  (fno, ho) <- openTmpFile "mhsout.hs"
  hClose ho
  runCPP flags fni fno
  ofile <- hGetContents =<< openFile fno ReadMode
  removeFile fni
  removeFile fno
  return ofile

-- Run a custom preprocessor.  Invoked with
--  cmd hsfilename inputfilename outputfilename [args]
runPreString :: Flags -> String -> [String] -> FilePath -> String -> IO String
runPreString flags pgm args fn ifile = do
  (fni, hi) <- openTmpFile "mhsprein.hs"
  hClose hi
  writeFile fni ifile
  (fno, ho) <- openTmpFile "mhspreout.hs"
  hClose ho
  let cmd = unwords $ map quote $ pgm : fn : fni : fno : args
  when (verbosityGT flags 1) $
    putStrLn $ "Run preprocessor: " ++ show cmd
  callCommand cmd
  ofile <- hGetContents =<< openFile fno ReadMode
  removeFile fni
  removeFile fno
  return ofile

mhsDefines :: [String]
mhsDefines =
  [ "-D__MHS__"                                 -- We are MHS
  -- The same symbols as GHC, e.g., darwin_HOST_OS and aarch64_HOST_ARCH.
  -- The compiled program runs where the compiler does, so BUILD is HOST.
  , "-D" ++ sym os   ++ "_HOST_OS"
  , "-D" ++ sym arch ++ "_HOST_ARCH"
  , "-D" ++ sym os   ++ "_BUILD_OS"
  , "-D" ++ sym arch ++ "_BUILD_ARCH"
  ]
  where sym = map (\ c -> if isAlphaNum c then c else '_')

runCPP :: Flags -> FilePath -> FilePath -> IO ()
runCPP flags infile outfile = do
  cpphs <- getCpphs
  let datadir = mhsdir flags
      mhsIncludes = ["-I" ++ datadir </> "src/runtime"]
      args = mhsDefines ++ cppArgs flags ++ mhsIncludes
      cmd = unwords $ map quote $ [cpphs, "--strip"] ++ args ++ [infile, "-O" ++ outfile]
  when (verbosityGT flags 1) $
    putStrLn $ "Run cpphs: " ++ show cmd
  callCommand cmd

-- The preprocessor to run: $MHSCPPHS if it is set, otherwise the cpphs
-- that comes with mhs.  That one is in the libexec directory next to the
-- bin directory of the compiler, i.e., libexec/cpphs when running inplace
-- and ~/.mcabal/libexec/cpphs when installed, so it does not have to be
-- in the PATH.  If it is not there, e.g., for a compiler that was installed
-- in some other way, use the cpphs in the PATH.
getCpphs :: IO FilePath
getCpphs = do
  mcpphs <- lookupEnv "MHSCPPHS"
  case mcpphs of
    Just cpphs -> return cpphs
    Nothing -> do
      binDir <- getBinDir
      let cpphs = binDir </> ".." </> "libexec" </> "cpphs"
          -- On Windows the file has a suffix, which is not needed to run it.
          file | _isWindows = cpphs <.> "exe"
               | otherwise  = cpphs
      exists <- doesFileExist file
      return $ if exists then cpphs else "cpphs"

-- Quote one shell word, closing and reopening quotes around single quotes.
quote :: String -> String
quote s = "'" ++ concatMap escape s ++ "'"
  where escape '\'' = "'\\''"
        escape c = [c]

runHsc2hs :: Flags -> FilePath -> IO String
runHsc2hs flags fni = do
  (fno, ho) <- openTmpFile "mhshsc2hs.hs"
  hClose ho
  mhsc2hs <- lookupEnv "MHSHSC2HS"
  let datadir = mhsdir flags
      hsc2hs = fromMaybe "hsc2hs" mhsc2hs
      mhsIncludes = ["-I" ++ datadir </> "src/runtime"
                    ,"-I" ++ datadir </> "src/runtime/unix"]
      args = mhsDefines ++ mhsIncludes ++ cppArgs flags
      cmd = unwords $ map quote $ [hsc2hs, "-o", fno] ++ args ++ [fni]
  when (verbosityGT flags 1) $
    putStrLn $ "Run hsc2hs: " ++ show cmd
  callCommand cmd
  ofile <- hGetContents =<< openFile fno ReadMode
  removeFile fno
  return ofile

packageDir :: String
packageDir = "packages"
packageSuffix :: String
packageSuffix = ".pkg"
packageTxtSuffix :: String
packageTxtSuffix = ".txt"

-- Find the module mn in the package path, and return it's contents.
findPkgModule :: Flags -> IdentModule -> CM (FilePath, (TModule [LDef], Symbols, Time))
findPkgModule flags mn = do
  t0 <- liftIO getTimeMilli
  let fn = moduleToFile mn <.> packageTxtSuffix
  mres <- liftIO $ openBinaryFilePath (pkgPaths flags) fn
  case mres of
    Just (pfn, hdl) -> do
      -- liftIO $ putStrLn $ "findPkgModule " ++ pfn
      pkg <- liftIO $ hGetContents hdl  -- this closes the handle
      let dir = take (length pfn - length fn) pfn  -- directory where the file was found
      loadPkg flags (dir ++ packageDir </> pkg)
      cash <- get
      case lookupCache mn cash of
        Nothing -> mhsError $ "package does not contain module " ++ pkg ++ " " ++ showIdent mn
        Just t -> do
          t1 <- liftIO getTimeMilli
          return (pfn, (t, noSymbols, t1 - t0))
    Nothing ->
      errorMessage (getSLoc mn) $
        "Module not found: " ++ show mn ++
        "\nsearch path=" ++ show (srcPaths flags) ++
        "\npackage path=" ++ show (pkgPaths flags)

loadPkg :: Flags -> FilePath -> CM ()
loadPkg flags fn = do
  when (loading flags || verbosityGT flags 0) $
    liftIO $ putStrLn $ "Loading package " ++ fn
  pkg <- liftIO $ readSerialized fn
  loadPkg' (Just fn) pkg
  loadDependencies flags

loadPkg' :: Maybe FilePath -> Package -> CM ()
loadPkg' mfn pkg = do
  when (pkgCompiler pkg /= mhsVersion) $
    mhsError $ "Package compiler version mismatch: file=" ++ fromMaybe (show $ pkgName pkg) mfn ++
               ", package=" ++ pkgCompiler pkg ++ ", compiler=" ++ mhsVersion
  modify $ addPackage mfn pkg

loadEmbedPkg :: Flags -> BS.ByteString -> CM ()
loadEmbedPkg flags bs = do
  pkg <- liftIO $ readSerializedBS bs
  when (loading flags || verbosityGT flags 0) $
    liftIO $ putStrLn $ "Loading embedded package " ++ showIdent (pkgName pkg)
  loadPkg' Nothing pkg

-- XXX add function to find&load package from package name

-- Load all packages that we depend on, but that are not already loaded.
loadDependencies :: Flags -> CM ()
loadDependencies flags = do
  loadedPkgs <- gets getPkgs
  let deps = concatMap pkgDepends loadedPkgs
      loaded = map pkgName loadedPkgs
      deps' = [ pv | pv@(p, _v) <- deps, p `notElem` loaded ]
  unless (null deps') $ do
    mapM_ (loadDeps flags) deps'
    loadDependencies flags  -- loadDeps can add new dependencies

-- Find a package in the package search path.
loadDeps :: Flags -> (IdentPackage, Version) -> CM ()
loadDeps flags (pid, pver) = do
  loaded <- gets (map pkgName . getPkgs)
  unless (pid `elem` loaded) $ do
    mres <- liftIO $ openBinaryFilePath (pkgPaths flags) (packageDir </> unIdent pid ++ "-" ++ showVersion pver <.> packageSuffix)
    case mres of
      Nothing -> mhsError $ "Cannot find package " ++ showIdent pid
      Just (pfn, hdl) -> do
        liftIO $ hClose hdl
        loadPkg flags pfn

-- Deal with literate Haskell
unlit :: FilePath -> String -> String
unlit fn = unlines . un 1 True . lines
  where
    un :: Int -> Bool -> [String] -> [String]
    un _ _ [] = []
    un n _ (l:ls) | all isSpace l = un (n+1) True ls
                  | Just r <- stripPrefix "\\begin{code}" l, all isSpace r = "" : code (n+1) ls
    un n spc (l@('#':_) : ls) = l : un (n+1) spc ls
    un n spc (('>':l):ls) | spc = (' ':l) : un (n+1) True ls
                          | otherwise = err n "missing blank before >"
    un n _ (_:ls) = un (n+1) False ls
    -- We allow non-blank to follow directly after >
    code :: Int -> [String] -> [String]
    code n ("\\end{code}":ls) = "" : un (n+1) False ls
    code n (l : ls) = l : code (n+1) ls
    code n [] = err n "unlit: missing \\end{code}"
    err :: Int -> String -> a
    err n s = mhsErrorLoc (SLoc fn n 1) $ "unlit: " ++ s

---------------

-- The source directories of the library: lib, and lib/libmhs, with the
-- modules that the compiler uses too.
libDirs :: FilePath -> [FilePath]
libDirs lib = [lib, lib </> "libmhs"]

-- The directory of the running executable.
getBinDir :: IO FilePath
getBinDir = takeDirectory <$> catch getExecutablePath (\ (_ :: SomeException) -> getProgName)

getPaths :: IO (FilePath, [FilePath], Maybe FilePath)
getPaths = do
  mdir <- lookupEnv "MHSDIR"
  let srcs = ["."]
  case mdir of
    -- If MHSDIR is set, use that and no package directories
    Just dir -> return (dir, srcs ++ libDirs (dir </> "lib"), Nothing)
    Nothing -> do
      -- There are two scenarios: either we are running inplace or installed
      binDir <- getBinDir                                                              -- ~/.mcabal/bin
      let upDir = binDir </> ".."
      inplace <- doesFileExist (upDir </> "src/runtime/eval.c")
      if inplace then do
        let libDir = upDir </> "lib"
            nogmpDir | not (wantGMP || wantImath) = [libDir </> "no-gmp"]
                     | otherwise                  = []
        return (upDir, srcs ++ nogmpDir ++ libDirs libDir, Nothing)
       else do
        let pkgDir = upDir </> "mhs-" ++ mhsVersion                                   -- ~/.mcabal/bin/../mhs-VERSION
            mhsDir = pkgDir </> "packages" </> "MicroHs-" ++ mhsVersion </> "data"    -- ~/.mcabal/bin/../mhs-VERSION/packages/MicroHs-VERSION/data
        return (mhsDir, srcs, Just pkgDir)
