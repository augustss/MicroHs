-- Copyright 2023-2026 Lennart Augustsson
-- See LICENSE file for full license.
{-# OPTIONS_GHC -Wno-unused-do-bind -Wno-unused-imports #-}
module MicroHs.Main(main) where
import qualified Prelude(); import MHSPrelude
import Control.Monad
import Control.Applicative
import qualified Data.ByteString.Char8 as BS
import Data.Char
import Data.List
import Data.Maybe
import System.Environment
import MicroHs.Compile
import MicroHs.CompileCache
import MicroHs.Config
import MicroHs.Desugar(LDef, staticPtrsIdent)
import MicroHs.EncodeData(encList)
import MicroHs.Error
import MicroHs.Exp(Exp(Var, Lit, App), allVarsExp)
import MicroHs.Expr(Lit(LInt, LForImp, LBStr))
import MicroHs.ExpPrint
import MicroHs.FFI
import MicroHs.Flags
import MicroHs.Ident
import qualified MicroHs.IdentMap as M
import MicroHs.Interactive
import MicroHs.Lex(readInt)
import MicroHs.List
import MicroHs.MakeCArray
import MicroHs.Package
import MicroHs.Translate
import MicroHs.TypeCheck(TModule(..), showValueExport, showTypeExport, showTypeExportAssocs, TypeExport)
--import MhsEval
import System.Cmd
import System.Exit
import System.FilePath
import System.Directory
import System.IO
import System.IO.Serialize
import System.IO.TimeMilli
import System.IO.Transducers(addLZMA, addBase64)
import Mhs.Text.PrettyPrint.HughesPJLiteClass(prettyShow)

main :: IO ()
main = do
  (mhsDir, srcs, mpkg) <- getPaths
  args <- getArgs
  let cargs = takeWhile (/= "--") args   -- the arguments after -- are for the program we run, see decodeArgs
  case () of
    _ | "-h" `elem` cargs -> putStrLn usage
    _ | "-?" `elem` cargs -> putStrLn usage
    _ | "--help" `elem` cargs -> putStrLn longUsage
    _ | "--version" `elem` cargs -> putStrLn $ "MicroHs, version " ++ mhsVersion ++ ", combinator file version " ++ combVersion
    _ | "--numeric-version" `elem` cargs -> putStrLn mhsVersion
    _ -> do
      -- Flag decoding happens twice, because we need to decode the flags to know
      -- how to read the config file, but we also need the config file for the
      -- default package search path.
      let (cflags, cmdls, _) = decodeArgs defaultFlags{ mhsdir = mhsDir } [] args  -- decode flags so we can read the config file
          cflags' = if null cmdls && null (cArgs cflags) then cflags{interactive = True} else cflags
      conf <- readConfig cflags'
      let paths = nub $ splitColonPath $ fromMaybe ('$':mHSPKG) $ lookup "mhs" conf >>= lookup "packageDbPath"
          (eflags, mdls, rargs) = decodeArgs dflags [] args  -- decode flags for real
            where dflags = defaultFlags{ pkgPaths = paths, srcPaths = srcs, mhsdir = mhsDir, interactive = interactive cflags' }
      paths' <- filter (not . null) . splitColonPath <$> expandPath mpkg (intercalate ":" $ pkgPaths eflags)
      paths'' <- nub <$> mapM canonicalizePath paths'
      let flags = eflags{ config = conf, pkgPaths = paths'' }

      when (verbosityGT flags 1) $
        putStrLn $ "flags = " ++ show flags
      preload' <- mapM (findAPackage flags) (preload flags)
      let flags' = flags { preload = preload' }
      withArgs rargs $ reportErrors $
        case () of
          _ | Just p <- listPkg flags'        -> mainListPkg flags' p
          _ | Just p <- buildPkg flags'       -> mainBuildPkg flags' p mdls
          _ | Just s <- evalArg flags'        -> mainEvalArg flags' s mdls
          _ | noCode flags'                   -> mainNoCode flags' mdls
          _ | installPkg flags'               -> mainInstallPackage flags' mdls
          _ | interactive flags'              -> mainInteractive flags' mdls
          _ | null mdls                       -> mainCompileC flags' [] ""
          _ | [s] <- mdls                     -> mainCompile flags' (mkIdentSLoc (SLoc "command-line" 0 0) s)
          _                                   -> mhsError usage

mHSPKG :: String
mHSPKG = "MHSPKG"

usage :: String
usage = "Usage: mhs [-h|?] [--help] [--version] [--numeric-version] [-v] [-q] [-l] [-s] [-r] [-C[R|W][PATH]] [-XCPP] [-XNoImplicitPrelude] [-DDEF] [-IPATH] [-T] [-z] [-b64] [-iPATH] [-oFILE] [-a[PATH]] [-L[FILE|PKG]] [-PPKG] [-Q PKG [DIR]] [-pFILE] [-tTARGET] [-optc OPTION] [-optl OPTION] [--interactive] [-eEXPR] [-ECMD] [-ddump-PASS] [--embed-packages PKG:...] [--embed-ffis PKG:...] [MODULENAME...|FILE] [-- ARG...]"

longUsage :: String
longUsage = usage ++ "\nOptions:\n" ++ details
  where
    details = "\
      \-?                 Print usage\n\
      \-a                 Clear package search path\n\
      \-aPATH             Add PATH to package search path\n\
      \-b64               Base64 encode the combinator code\n\
      \-C[PATH]           Read and write compilation cache, optionally at PATH (default .mhscache)\n\
      \-CR[PATH]          Read compilation cache, optionally from PATH\n\
      \-CW[PATH]          Write compilation cache, optionally to PATH\n\
      \-c                 Do not generate executable\n\
      \-Dxxx              Pass -Dxxx to cpphs\n\
      \-ddump-PASS        Debug, print AST after PASS\n\
      \                   Possible passes: preproc, parse, derive, typecheck, desugar, toplevel, combinator, linked, all\n\
      \-ECMD              Set editor for :edit command\n\
      \-eEXPR             Evaluate EXPR\n\
      \-embed-ffis PKG*   Embed packages FFI stubs in mhs binary\n\
      \-embed-packages PKG* Embed packages in mhs binary\n\
      \-fno-code          Do not generate code\n\
      \-F                 Run a preprocessor\n\
      \-h                 Print usage\n\
      \--help             Print this message\n\
      \-Ixxx              Pass -Ixxx to cpphs\n\
      \-iPATH             Add PATH to module search path\n\
      \--interactive      Start interactive mode even with module arguments\n\
      \-l                 Show every time a module is loaded\n\
      \-L[FILE|PKG]       List all modules of a package\n\
      \--numeric-version  Print the version number\n\
      \-oFILE             Output to FILE\n\
      \                   If FILE ends in .comb produce a combinator file\n\
      \                   If FILE ends in .c produce a C file\n\
      \                   Otherwise compile the combinators together with the runtime system to produce a regular executable\n\
      \-optF FLAG         Pass the FLAG to the -F preprocessor\n\
      \-optc OPTION       Options for the C compiler\n\
      \-optl OPTION       Options passed by mhs to the C compiler for the linker\n\
      \-PPKG              Build package PKG\n\
      \-pFILE             Pre-load package\n\
      \-pgmF CMD          Use CMD for the -F preprocessor\n\
      \-Q PKG [DIR]       Install package PKG\n\
      \-q                 Decrease verbosity (flag can be repeated)\n\
      \-r                 Run directly\n\
      \-s                 Show compilation speed in lines/s\n\
      \--stdin            Use stdin in interactive system\n\
      \-T                 Generate dynamic function usage statistics\n\
      \-tTARGET           Select target\n\
      \                   Distributed targets: unix, emscripten, windows, tcc, environment\n\
      \                   Targets can be defined in mhs.conf\n\
      \-v                 Increase verbosity (flag can be repeated)\n\
      \--version          Print the version\n\
      \-XCPP              Run cpphs on source files\n\
      \-XNoCPP            Do not run cpphs on source files\n\
      \-XNoImplicitPrelude Do not add an implicit 'import Prelude'\n\
      \-XImplicitPrelude  Add an implicit 'import Prelude' (default)\n\
      \-z                 Compress the combinator code\n\
      \-- ARG...          End of the mhs arguments, pass ARG... to the program being run (with -r)\n\
      \"

decodeArgs :: Flags -> [String] -> [String] -> (Flags, [String], [String])
decodeArgs f mdls [] = (f, mdls, [])
decodeArgs f mdls (arg:args) =
  case arg of
    "--"        -> (f, mdls, args)              -- leave arguments after -- for any program we run
    "-v"        -> decodeArgs f{verbose = verbose f + 1} mdls args
    "-q"        -> decodeArgs f{verbose = -1} mdls args
    "-r"        -> decodeArgs f{runIt = True} mdls args
    "-l"        -> decodeArgs f{loading = True} mdls args
    "-s"        -> decodeArgs f{speed = True} mdls args
    "-c"        -> decodeArgs f{noLink = True} mdls args
    "-CR"       -> decodeArgs f{readCache = True} mdls args
    "-CW"       -> decodeArgs f{writeCache = True} mdls args
    "-C"        -> decodeArgs f{readCache = True, writeCache = True} mdls args
    '-':'C':'R':s@(_:_) -> decodeArgs f{readCache = True, cacheName = s} mdls args
    '-':'C':'W':s@(_:_) -> decodeArgs f{writeCache = True, cacheName = s} mdls args
    '-':'C':s@(_:_)     -> decodeArgs f{readCache = True, writeCache = True, cacheName = s} mdls args
    "-T"        -> decodeArgs f{useTicks = True} mdls args
    '-':'X':ext | Just f' <- applyXFlag f ext -> decodeArgs f' mdls args
    "-z"        -> decodeArgs f{compress = True} mdls args
    "-b64"      -> decodeArgs f{base64 = True} mdls args
    "-Q"        -> decodeArgs f{installPkg = True} mdls args
    "-o" | s : args' <- args
                -> decodeArgs f{output = s} mdls args'
    "-optc" | s : args' <- args
                -> decodeArgs f{cArgs = cArgs f ++ [s]} mdls args'
    "-optl" | s : args' <- args
                -> decodeArgs f{lArgs = lArgs f ++ [s]} mdls args'
    "-optF" | s : args' <- args
                -> decodeArgs f{fArgs = fArgs f ++ [s]} mdls args'
    "-pgmF" | s : args' <- args
                -> decodeArgs f{fPgm = Just s} mdls args'
    "-interactive-print" | s : args' <- args
                -> decodeArgs f{iPrint = Just s} mdls args'
    "-F"        -> decodeArgs f{doF = True} mdls args
    "--stdin"   -> decodeArgs f{useStdin = True} mdls args
    "--interactive"   -> decodeArgs f{interactive = True} mdls args
    "--embed-ffis" | s : args' <- args
                -> decodeArgs f{embedFFIs = embedFFIs f ++ splitColonPath s} mdls args'
    "--embed-packages" | s : args' <- args, let ps = splitColonPath s
                -> decodeArgs f{embedPkgs = embedPkgs f ++ ps, embedFFIs = embedFFIs f ++ ps} mdls args'
    "-fno-code" -> decodeArgs f{noCode = True} mdls args
    '-':'i':[]  -> decodeArgs f{srcPaths = []} mdls args
    '-':'i':s   -> decodeArgs f{srcPaths = srcPaths f ++ splitColonPath s} mdls args
    '-':'o':s   -> decodeArgs f{output = s} mdls args
    '-':'t':s   -> decodeArgs f{target = s} mdls args
    '-':'D':_   -> decodeArgs f{cppArgs = cppArgs f ++ [arg]} mdls args
    '-':'I':_   -> decodeArgs f{cppArgs = cppArgs f ++ [arg]} mdls args
    '-':'P':s   -> decodeArgs f{buildPkg = Just s} mdls args
    '-':'a':[]  -> decodeArgs f{pkgPaths = []} mdls args
    '-':'a':s   -> decodeArgs f{pkgPaths = pkgPaths f ++ splitColonPath s} mdls args
    '-':'L':s   -> decodeArgs f{listPkg = Just s} mdls args
    '-':'p':s   -> decodeArgs f{preload = preload f ++ [s]} mdls args
    '-':'E':s   -> decodeArgs f{editor = Just s} mdls args
    '-':'e':s   -> decodeArgs f{evalArg = Just s} mdls args
    _ | Just r  <- stripPrefix "-ddump-" arg, Just d <- lookup r dumpFlagTable ->
                   decodeArgs f{dumpFlags = d : dumpFlags f} mdls args

    '-':_       -> mhsError $ "Unknown flag: " ++ arg ++ "\n" ++ usage
    _ | arg `hasTheExtension` ".c" || arg `hasTheExtension` ".o" || arg `hasTheExtension` ".a"
                -> decodeArgs f{cArgs = cArgs f ++ [arg]} mdls args
      | arg `hasTheExtension` ".js"
                -> decodeArgs f{jsFiles = jsFiles f ++ [arg]} mdls args
      | otherwise
                -> decodeArgs f (mdls ++ [arg]) args
  where
    dumpFlagTable = [(drop 1 $ show d, d) | d <- [minBound..maxBound]]

readConfig :: Flags -> IO Config
readConfig flags = do
  let cfFilePath = mhsdir flags </> "mhs.conf"
  exists <- doesFileExist cfFilePath
  if not exists then do
    -- If interactive, we don't need the conf file
    when (verbosityGT flags (-1) && not (interactive flags)) $
      putStrLn $ "Warning: cannot find config file: " ++ cfFilePath
    return []
   else do
    cfFile <- readFile cfFilePath
    case parseConfig cfFilePath cfFile of
      Left e -> do
        putStrLn $ "Cannot parse " ++ cfFilePath
        when (verbosityGT flags 0) $
          putStrLn e
        return []
      Right cfs -> do
        when (verbosityGT flags 1) $
          putStrLn $ "Read config file " ++ show cfFilePath ++ ". Possible targets: " ++ show (map fst cfs)
        return cfs

findSection :: Flags -> IO [(Key, Value)]
findSection flags = do
  case lookup (target flags) (config flags) of
    Nothing ->
      mhsError $ "Cannot find config section: " ++ target flags ++ ", available=" ++ unwords (map fst (config flags))
    Just cs -> do
      when (verbosityGT flags 0) $
        putStrLn $ "Found target: " ++ show (target flags, cs)
      return cs

getSectionKey :: [(Key, Value)] -> Key -> Value -> Value
getSectionKey sect key dflt = fromMaybe dflt $ lookup key sect

mainBuildPkg :: Flags -> String -> [String] -> IO ()
mainBuildPkg flags namever amns = do
  when (verbose flags > 0) $
    putStrLn $ "Building package " ++ namever
  let mns = map mkIdent amns
  cash <- compileMany flags mns emptyCache
  let mdls = getCompMdls cash
      (name, ver) = splitNameVer namever
      (exported, other) = partition ((`elem` mns) . tModuleName) mdls
      pkgDeps = map (\ p -> (pkgName p, pkgVersion p)) $ getPkgs cash
      pkg = Package { pkgName = mkIdent name
                    , pkgVersion = ver
                    , pkgCompiler = mhsVersion
                    , pkgOptl = lArgs flags
                    , pkgExported = exported
                    , pkgOther = other
                    , pkgTables = getCacheTables cash
                    , pkgDepends = pkgDeps }
  --print (map tModuleName $ pkgOther pkg)
  t1 <- getTimeMilli
  when (verbose flags > 0) $
    putStrLn $ "Writing package " ++ namever ++ " to " ++ output flags
  writeSerializedCompressed (output flags) (forcePackage pkg)
  t2 <- getTimeMilli
  when (verbose flags > 0) $
    putStrLn $ "Compression time " ++ show (t2 - t1) ++ " ms"

mainNoCode :: Flags -> [String] -> IO ()
mainNoCode flags amns = do
  when (verbose flags > 0) $
    putStrLn "Building"
  let mns = map mkIdent amns
  t1 <- getTimeMilli
  cash <- compileMany flags mns emptyCache
  let mdls = getCompMdls cash
  force mdls `seq` putStrLn "No code generated"
  t2 <- getTimeMilli
  when (verbose flags > 0) $
    putStrLn $ "Build time " ++ show (t2 - t1) ++ " ms"

splitNameVer :: String -> (String, Version)
splitNameVer s =
  case span (\ c -> isDigit c || c == '.') (reverse s) of
    (rver, '-':rname) | not (null is)  -> (reverse rname, makeVersion is)
      where is = readVersion (reverse rver)
    _ -> mhsError $ "package name not of the form name-version:" ++ show s
  where readVersion = map readInt . words . map (\ c -> if c == '.' then ' ' else c)

-- Take a file name of a package, or just a package name,
-- return the full name of the package file.
-- It's an error if no unique package can be found.
findAPackage :: Flags -> FilePath -> IO FilePath
findAPackage flags pkgnm = do
  ok <- doesFileExist pkgnm
  if ok then
    return pkgnm
   else do
    dirpkgs <- findAllPackages flags
    let isVers = all (`elem` "0123456789-.")
    case [ pdir </> pkg <.> packageSuffix | (pdir, pkgs) <- dirpkgs, pkg <- pkgs, Just suf <- [stripPrefix pkgnm pkg], isVers suf ] of
      [] -> mhsError $ "Package not found: " ++ show pkgnm
      [s] -> return s
      ss -> mhsError $ "Package is ambigous: " ++ show (pkgnm, ss)

mainListPkg :: Flags -> FilePath -> IO ()
mainListPkg flags "" = mainListPackages flags
mainListPkg flags pkgnm = do
  pkgfn <- findAPackage flags pkgnm
  pkg <- readSerialized pkgfn
  putStrLn $ "name: " ++ showIdent (pkgName pkg)
  putStrLn $ "version: " ++ showVersion (pkgVersion pkg)
  putStrLn $ "compiler: mhs-" ++ pkgCompiler pkg
  putStrLn $ "depends: " ++ unwords (map (\ (i, v) -> showIdent i ++ "-" ++ showVersion v) (pkgDepends pkg))
  putStrLn $ "linker opts: " ++ unwords (pkgOptl pkg)

  let oneMdl tmdl = do
        putStrLn $ "  " ++ showIdent (tModuleName tmdl)
        when (verbosityGT flags 0) $ do
          putStrLn $ "  file = " ++ slocFile (slocIdent (tModuleName tmdl))
          printExperted tmdl
        when (verbosityGT flags 1) $
          printDefinitions tmdl
  putStrLn "exposed-modules:"
  mapM_ oneMdl (pkgExported pkg)
  putStrLn "other-modules:"
  mapM_ oneMdl (pkgOther pkg)

printExperted :: TModule a -> IO ()
printExperted tmdl = do
  putStrLn "  values:"
  mapM_ (putStrLn . ("    " ++) . showValueExport) (tValueExps tmdl)
  putStrLn "  types:"
  mapM_ printTypeExport (tTypeExps tmdl)

printTypeExport :: TypeExport -> IO ()
printTypeExport te = do
  putStrLn $ "    " ++ showTypeExport te
  putStrLn $ unlines $ map ("      " ++) (showTypeExportAssocs te)

printDefinitions :: TModule [(Ident, a)]-> IO ()
printDefinitions tmdl = do
  putStrLn "  top level definitions"
  putStrLn $ unwords (map (showIdent . fst) $ tBindingsOf tmdl)

mainCompile :: Flags -> Ident -> IO ()
mainCompile flags mn = do
  t0 <- getTimeMilli
  (cash, (rmn, allDefs')) <- do
    cash <- getCached flags
    (rds, _, cash') <- compileCacheTop flags mn cash
    maybeSaveCache flags cash'
    return (cash', rds)

  t1 <- getTimeMilli
  allDefs <- addStaticPtrs cash rmn <$> addEmbedPkgs flags allDefs'
  let
    mainName = qualIdent rmn (mkIdent "main")
    cmdl = (allDefs, if noLink flags then Lit (LInt 0) else Var mainName)
    (forExps, outCMdl@(outDefs, _xxx), labelNames) = renumberCMdlNames cmdl
    outData = toStringCMdl outCMdl
    numOutDefs = length outData
    numDefs = length allDefs
  when (verbosityGT flags 0) $
    putStrLn $ "top level defns:      " ++ padLeft 6 (show numOutDefs) ++ " (unpruned " ++ show numDefs ++ ")"
  let printLDefs = mapM_ (\ (i, e) -> putStrLn $ showIdent i ++ " = " ++ toStringP e "")
  dumpIf flags Dlinked $ do
    putStrLn "linked:"; printLDefs (removeUnused cmdl)
  dumpIf flags Dtoplevel $ do
    putStrLn "toplevel:"; printLDefs allDefs
  if runIt flags then
    translateAndRun outCMdl
   else do
    seq (length outData) (return ())
    t2 <- getTimeMilli
    when (verbosityGT flags 0) $
      putStrLn $ "final pass            " ++ padLeft 6 (show (t2-t1)) ++ "ms"

    when (speed flags) $ do
      let fns = filter (isSuffixOf ".hs") $ map (slocFile . slocIdent) $ cachedNonPkgModuleNames cash
      locs <- fromIntegral . sum . map (length . lines) <$> mapM readFile fns
      putStrLn $ show (locs * 1000 `div` (t2 - t0)) ++ " lines/s"

    -- embedPkg are the packages we are embedding in the binary.
    -- embedded are the packages embeddd in this binary.
    embedPkg <- mapM (getPackage flags) (embedFFIs flags)
    let embedded = concatMap packageModules (getEmbedPkgs cash)
    let (cFFI, hFFI) = makeFFI flags forExps embedded
                               (outDefs : map (packageDefs . snd) embedPkg)
        cCode = "#include \"mhsffi.h\"\n" ++ makeCArray flags outData ++ cFFI

    let outFile = output flags
    -- Generate stub file for 'foreign export'
    unless (null forExps) $ do
      let stubName = takeDirectory outFile </> dropExtension (showIdent mn) ++ "_stub.h"
      when (verbosityGT flags 0) $
        putStrLn $ "generate stub: " ++ stubName
      writeFile stubName hFFI
    -- Decode what to do:
    --  * file ends in .comb: write combinator file
    --  * file ends in .c: write C version of combinator
    --  * otherwise, write C file and compile to a binary with cc
    if outFile `hasTheExtension` ".comb" || outFile `hasTheExtension` ".combffi" then do
      h <- openBinaryFile outFile WriteMode
      h' <- if base64 flags then do addBase64 h else return h
      h'' <- if compress flags then do hPutChar h' 'z'; addLZMA h' else return h'
      BS.hPutStr h'' (BS.pack outData)
      when (outFile `hasTheExtension` ".combffi") $ do
        -- add FFI info
        hPutStrLn h'' "\n#####FFI"
        let putFFI (Lit (LForImp _ i n t)) = hPutStrLn h'' $ n ++ " = " ++ show i ++ " :: " ++ prettyShow t
            putFFI _ = return ()
            -- As in MicroHs.FFI: the compiler wraps a pure import (in performIO), and an
            -- asynchronous JavaScript import (which waits for its Promise).
            unwrap (App _ a) = a
            unwrap a = a
        mapM_ (putFFI . unwrap . snd) outDefs
        -- add the names of the definitions, after their labels
        hPutStrLn h'' "#####Names"
        mapM_ (\ (l, i) -> hPutStrLn h'' $ l ++ " " ++ showIdent i) labelNames
      hClose h''
     else if outFile `hasTheExtension` ".c" then
      writeFile outFile cCode
     else do
       (fn, h) <- openTmpFile "mhsc.c"
       let ppkgs = getPathPkgs cash
       hPutStr h cCode
       hClose h
       mainCompileC flags (embedPkg ++ ppkgs) fn
       removeFile fn

mainCompileC :: Flags -> [(FilePath, Package)] -> FilePath -> IO ()
mainCompileC flags pkgs infile = do
  let ppkgs  = map fst pkgs
      poptls = filter (not . null . pkgOptl) $ map snd pkgs
  when (verbosityGT flags 0) $
    putStrLn $ "used packages: " ++ show ppkgs
  ct1 <- getTimeMilli
  let dir = mhsdir flags
      incDirs = map (convertToInclude "include") ppkgs
      cDirs   = map (convertToInclude "cbits") ppkgs
      jsDirs  = map (convertToInclude "jsbits") ppkgs
      outFile = output flags
  incDirs' <- filterM doesDirectoryExist incDirs
  cDirs'   <- filterM doesDirectoryExist cDirs
  jsDirs'  <- filterM doesDirectoryExist jsDirs
  -- JavaScript files from packages (jsbits directory) and the command line (FILE.js)
  pkgJs <- concat <$> mapM (\ d -> map (d </>) . filter (".js" `isSuffixOf`) . sort <$> listDirectory d) jsDirs'
  -- print (map fst $ getPathPkgs cash, (incDirs, incDirs'), (cDirs, cDirs'))
  let incs = unwords $ map ("-I" ++) incDirs'
      defs = "-D__MHS__"
      cpps = concatMap (\ a -> "'" ++ a ++ "' ") (cppArgs flags)  -- Use all CPP args from the command line
      rtdir = dir ++ "/src/runtime"
  sect <- findSection flags
  -- Installing compiles eval.c to eval.o, for the default target (see Tools/Install.hs).
  -- Use it if it is not older than eval.c, and no flags could make it differ from compiling eval.c.
  -- Same age counts, since the times are in seconds and installing with, e.g., ghcup copies
  -- both files at the same time.
  -- (cArgs also has the extra C files from the command line, they do not matter.)
  let evalC = rtdir </> "eval.c"
      evalO = rtdir </> "eval.o"
      sameFlags = target flags == target defaultFlags && null (cppArgs flags) &&
                  not (any ("-" `isPrefixOf`) (cArgs flags))
  hasEvalO <- if sameFlags then doesFileExist evalO else return False
  evalFile <-
    if hasEvalO then do
      tc <- getModificationTime evalC
      to <- getModificationTime evalO
      return $ if to >= tc then evalO else evalC
    else
      return evalC
  let vjs = getSectionKey sect "js" ""
      jsFs = pkgJs ++ jsFiles flags
      jsOpts = if null vjs then [] else concatMap (\ f -> [vjs, f]) jsFs
  when (not (null jsFs) && null vjs && verbosityGT flags 0) $
    putStrLn $ "Warning: JavaScript files ignored, target " ++ target flags ++ " has no js option: " ++ unwords jsFs
  let optls = concatMap pkgOptl poptls -- optl from pkgs
      vcc      = getSectionKey sect "cc"      "cc"
      vccflags = getSectionKey sect "ccflags" ""
      vcclibs  = getSectionKey sect "cclibs"  ""
      vconf    = getSectionKey sect "conf"    "unix"
      vcout    = getSectionKey sect "cout"    "-o"
      useAsm   = hasASM && vconf /= "windows"
      cmd = unwords $ [vcc,
                       vccflags,
                       "-I" ++ rtdir,
                       "-I" ++ rtdir </> vconf,
                       incs,
                       defs] ++
                       [ "-DWANT_ASM=0" | not useAsm ] ++
                       [cpps] ++
                       cArgs flags ++
                       lArgs flags ++
                       optls ++
                       jsOpts ++
                       map (++ "/*.c") cDirs' ++
                      [ rtdir </> "main.c" | not (noLink flags) ] ++
                      [ evalFile ] ++
                      [ rtdir </> "eval_asm.S" | useAsm ] ++
                      [ infile,
                        vcclibs,
                        vcout ++ outFile
                      ]
  when (verbosityGT flags 0) $
    putStrLn $ "Execute: " ++ show cmd
  ec <- system cmd
  when (ec /= ExitSuccess) $
    mhsError $ "command failed: " ++ cmd
  ct2 <- getTimeMilli
  when (verbosityGT flags 0) $
    putStrLn $ "C compilation         " ++ padLeft 6 (show (ct2-ct1)) ++ "ms"

mainInstallPackage :: Flags -> [FilePath] -> IO ()
mainInstallPackage flags [pkgfn, dir] = do
  when (verbosityGT flags (-1)) $
    putStrLn $ "Installing package " ++ pkgfn ++ " in " ++ dir
  pkg <- readSerialized pkgfn
  let pdir = dir </> packageDir
      pkgout = unIdent (pkgName pkg) ++ "-" ++ showVersion (pkgVersion pkg) <.> packageSuffix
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
mainInstallPackage flags [pkgfn] =
  case pkgPaths flags of
    [] -> mhsError "pkgPaths is empty"
    frst:_ -> mainInstallPackage flags [pkgfn, frst]
mainInstallPackage _ _ = mhsError usage

findAllPackages :: Flags -> IO [(FilePath, [String])]
findAllPackages flags = concat <$> mapM list (pkgPaths flags)
  where list dir = do
          let pdir = dir </> packageDir
          ok <- doesDirectoryExist pdir
          if ok then do
            files <- getDirectoryContents pdir
            let pkgs = [ b | f <- files, Just b <- [stripSuffix packageSuffix f] ]
            return [(pdir, pkgs)]
           else
            return [(pdir, [])]

mainListPackages :: Flags -> IO ()
mainListPackages flags = mapM_ one =<< findAllPackages flags
  where one (pdir, pkgs) = do
          putStrLn $ pdir ++ ":"
          mapM_ (\ p -> putStrLn $ "  " ++ p) (sort pkgs)

-- Convert something like
--   .../.mcabal/mhs-0.10.3.0/packages/base-0.10.3.0.pkg
-- into
--   .../.mcabal/mhs-0.10.3.0/packages/base-0.10.3.0/include
convertToInclude :: String -> FilePath -> FilePath
convertToInclude inc pkg = dropExtension pkg </> inc

hasTheExtension :: FilePath -> String -> Bool
hasTheExtension f e = e `isSuffixOf` f

-- Get all definitions from a package.
-- Used to produce FFI wrappers for embedded packages.
getPackage :: Flags -> String -> IO (FilePath, Package)
getPackage flags pkgnm = do
  pkgfn <- findAPackage flags pkgnm
  pkg <- readSerialized pkgfn
  return (pkgfn, pkg)

addEmbedPkgs :: Flags -> [LDef] -> IO [LDef]
addEmbedPkgs flags ds | null (embedPkgs flags) = return ds
                      | otherwise = do
  let get pkgnm = do
        pkgfn <- findAPackage flags pkgnm
        BS.readFile pkgfn
  bss <- mapM get (embedPkgs flags)
  let ps = encList $ map (Lit . LBStr) bss
      rep ie@(i, _) | i == mkIdent "MicroHs.Embed.packages" = (i, ps)
                    | otherwise = ie

  when (verbosityGT flags 0) $
    putStrLn $ "Embedded " ++ show (embedPkgs flags)
  return $ map rep ds

-- Make Mhs.StaticPtr._staticPtrTables the lists of static pointers
-- (see MicroHs.Desugar.staticPtrsIdent) of the modules that the main module
-- uses, directly or indirectly.  The cache can have other modules, they are not
-- part of the program.
-- A module uses the modules it imports and the modules whose definitions it refers to.
-- A package module has no list of imports, so only the second kind counts for it.
addStaticPtrs :: Cache -> Ident -> [LDef] -> [LDef]
addStaticPtrs cash mn ds | null sms  = ds
                         | otherwise = map rep ds
  where
    mdls = cachedModules cash
    -- The modules with static pointers, M.keys gives them in a fixed order.
    sms = M.keys $ M.fromList [ (m, ()) | tm <- mdls, let m = tModuleName tm, any ((== staticPtrsIdent m) . fst) (tBindingsOf tm) ]
    imps = M.fromList (getImportDeps cash)
    defMdl = M.fromList [ (i, tModuleName tm) | tm <- mdls, (i, _) <- tBindingsOf tm ]
    bnds = M.fromList [ (tModuleName tm, tBindingsOf tm) | tm <- mdls ]
    uses m = fromMaybe [] (M.lookup m imps) ++
             maybe [] (concatMap (mapMaybe (`M.lookup` defMdl) . allVarsExp . snd)) (M.lookup m bnds)
    reach seen [] = seen
    reach seen (m:ms) | isJust (M.lookup m seen) = reach seen ms
                      | otherwise = reach (M.insert m () seen) (uses m ++ ms)
    used = reach M.empty [mn]
    ps = encList [ Var (staticPtrsIdent m) | m <- sms, isJust (M.lookup m used) ]
    rep ie@(i, _) | i == mkIdent "Mhs.StaticPtr._staticPtrTables" = (i, ps)
                  | otherwise = ie

expandPath :: Maybe FilePath -> FilePath -> IO FilePath
expandPath = expandEnv . expandEnvLookup

expandEnvLookup :: Maybe FilePath -> String -> IO String
expandEnvLookup (Just s) mpkg | mpkg == mHSPKG = fromMaybe s <$> lookupEnv mpkg
expandEnvLookup _ "VERSION" = return mhsVersion
expandEnvLookup _ name = fromMaybe "" <$> lookupEnv name

expandEnv :: (String -> IO String) -> String -> IO String
expandEnv _ "" = return ""
expandEnv f ('$':cs) = do
  let (name, rest) = span isMacroName cs
      isMacroName c = isAlphaNum c || c == '_'
  repl <- f name
  (repl ++) <$> expandEnv f rest
expandEnv f (c:cs) =
  (c :) <$> expandEnv f cs

copyFileBS :: FilePath -> FilePath -> IO ()
copyFileBS src dst = BS.readFile src >>= BS.writeFile dst
