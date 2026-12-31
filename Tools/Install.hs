module Install where
import Control.Monad
import qualified Data.ByteString as BS
import Data.Char
import Data.List
import Data.Maybe
import Data.Version
import Data.Word
import Foreign.Storable
import Foreign.Marshal.Utils
import Foreign.Ptr
import System.Directory
import System.Environment
import System.FilePath
import System.Process
import System.IO.Serialize
import System.IO.TimeMilli
import Text.Printf
import MicroHs.Config
import MicroHs.Ident(showIdent)
import MicroHs.Package
import MicroHs.TypeCheck(tModuleName)

type CConf = [(Key, Value)]


main :: IO ()
main = do
  start <- getTimeMilli
  args <- getArgs
  let flags = decodeArgs defaultFlags args
  confText <- macroExpand flags <$> readFile (confFile flags)
  home <- getHomeDirectory
  let conf = either (\ s -> error $ "cannot parse config " ++ s) id $
                    parseConfig (confFile flags) confText
      cc = fromMaybe (error $ "Cannot locate section " ++ target flags) $
              lookup (target flags) conf
      exe | target flags == "windows" = "exe"
          | otherwise                 =  ""
      inst = fromMaybe (home </> ".mcabal") (instDirM flags)
      flags' = flags { exeSuffix = exe, cconf = cc, instDir = inst, conf = confText
                     , libraries = getLibraries conf }

  install flags'

  end <- getTimeMilli
  when (verbose flags) $ do
    let delta = (end - start) `quot` 100
        (sec, tenths) = delta `quotRem` 10
    putStrLn $ "Install time: " ++ show sec ++ "." ++ show tenths ++ "s"

install :: Flags -> IO ()
install flags = do
  time "instBin" $ instBin flags
  vers <- init <$> mhsOut flags ["--numeric-version"]
  let flags' = flags { version = vers }
  time "mkMachdep" $ mkMachdep flags'
  time "mkConf" $ mkConf flags'
  time "copyRTS" $ copyRTS flags'
  time "copyBase" $ copyBase flags'
  time "registerBase" $ registerBase flags'
  time "checkPath" $ checkPath flags'
  time "pgo" $ optMhs flags'

-- The programs go in bin, except cpphs, which goes in libexec next to it.
-- It is mhs that runs cpphs, and it looks for it there, so cpphs does not
-- have to be in the PATH.
instBin :: Flags -> IO ()
instBin flags = do
  let exes = [ ("bin", pgm) | pgm <- ["mhs", "mcabal", "tester", "mhs-lsp"] ] ++ [("libexec", "cpphs")]
      dirs = nub (map fst exes)
  mapM_ (mkdir flags) dirs
  time "compileEval" $ compileEval flags
  mapM_ (uncurry (buildBin flags)) exes
  mapM_ (mkdir flags . (instDir flags </>)) dirs
  mapM_ (uncurry (cpbin flags)) exes

-- Copy a program from a directory here to the same directory of the installation.
cpbin :: Flags -> FilePath -> String -> IO FilePath
cpbin flags dir pgm = do
  let exe = dir </> pgm <.> exeSuffix flags
      dst = instDir flags </> exe
  copy flags exe dst
  return dst

mkMachdep :: Flags -> IO ()
mkMachdep flags =
  machdep flags $ "src" </> "runtime" </> "MachDeps.h"

mkConf :: Flags -> IO ()
mkConf flags = do
  msg flags "create mhs.conf"
  unless (dryRun flags) $
    writeFile "mhs.conf" (conf flags)

copyRTS :: Flags -> IO ()
copyRTS flags = do
  let mCabalMhs = instDir flags </> ("mhs-" ++ version flags)
  let mData = mCabalMhs </> "packages" </> ("MicroHs-" ++ version flags) </> "data"
      rts = "src" </> "runtime"
  time "mkdir eData" $ mkdir flags mData
  time "copy mhs.conf" $ copy flags "mhs.conf" (mData </> "mhs.conf")
  time "copyDir" $ copyDir flags rts (mData </> rts)
  time "instEval" $ instEval flags (mData </> rts)

-- The runtime, eval.c, compiled to an object file, see compileEval.
evalObj :: FilePath
evalObj = "bin" </> "eval.o"

-- Compile the runtime, eval.c, to eval.o.  Compiling eval.c takes a while,
-- so it is done once, here: the programs are linked with eval.o (see buildBin),
-- and so are the programs that the installed mhs makes (see instEval).
compileEval :: Flags -> IO ()
compileEval flags = do
  let ccf = cconf flags
      rts = "src" </> "runtime"
  cc flags ([get ccf "ccflags", "-I" ++ rts, "-I" ++ (rts </> get ccf "conf")] ++
            asmFlags flags ++
            ["-c", rts </> "eval.c", getD ccf "-o" "cobj" ++ evalObj])

-- Install eval.o next to the installed eval.c, along with eval.o.flags recording
-- the cc, ccflags, and conf used to build it.  mhs links with eval.o instead of
-- compiling eval.c when eval.o is not older than eval.c, eval.o.flags matches
-- the section in mhs.conf, the target is the default one, and there are no extra
-- C flags (see mainCompileC in MicroHs.Main).  So it is only installed for the
-- default target.  It is copied after eval.c, so it is not the older one.
-- An old eval.o is removed first, copyDir may have brought one.
instEval :: Flags -> FilePath -> IO ()
instEval flags rts = do
  let evalO = rts </> "eval.o"
      evalFlags = rts </> "eval.o.flags"
      ccf = cconf flags
  old <- doesFileExist evalO
  when old $ do
    msg flags $ "rm " ++ evalO
    unless (dryRun flags) $ removeFile evalO
  oldF <- doesFileExist evalFlags
  when oldF $ do
    msg flags $ "rm " ++ evalFlags
    unless (dryRun flags) $ removeFile evalFlags
  when (target flags == target defaultFlags) $ do
    copy flags evalObj evalO
    let info = unlines [getD ccf "cc" "cc", getD ccf "" "ccflags", getD ccf "unix" "conf"]
    msg flags $ "create " ++ evalFlags
    unless (dryRun flags) $ writeFile evalFlags info

copyBase :: Flags -> IO ()
copyBase flags = do
  let mCabalMhs = instDir flags </> ("mhs-" ++ version flags)
  mkdir flags mCabalMhs
  out <- mhsOut flags ["-Q", "generated" </> "base.pkg", mCabalMhs]
  msg flags out

-- Packages from Hackage depend on base-4.x, and on bytestring, text, etc.,
-- whose modules are part of the base of mhs.  Say so in Cabal registration
-- files next to the installed packages: one for base, and one for each
-- library bundled with it, which depends on base and has no package file
-- of its own.  Tools like cabal can then read them instead of keeping a
-- table of their own.  The libraries are given by the [library] sections
-- of the config file.
registerBase :: Flags -> IO ()
registerBase flags = do
  pkg <- readSerialized ("generated" </> "base.pkg") :: IO Package
  let mhsDir = "mhs-" ++ version flags
      mCabalMhs = instDir flags </> mhsDir
      pkgDir = "${pkgroot}" </> mhsDir </> "packages"
      baseName = showIdent (pkgName pkg)
      baseId = baseName ++ "-" ++ showVersion (pkgVersion pkg)
      (bases, libs) = partition ((== baseName) . libName) (libraries flags)
      base =
        case bases of
          [b] -> b
          _ -> error $ "There must be exactly one [library] for " ++ baseName
      prefixes l = fromMaybe (error $ "The [library] for " ++ libName l ++ " has no modules") (libModules l)
      modules = map (showIdent . tModuleName)
      exported = modules (pkgExported pkg)
      bundles ps m = any (\ p -> m == p || (p ++ ".") `isPrefixOf` m) ps
      inBase = bundles (fromMaybe [] (libModules base))
      isIn l m = bundles (prefixes l) m && not (inBase m)
      isBundled m = any (`isIn` m) libs
      register pid flds = do
        let file = mCabalMhs </> pid <.> "conf"
        msg flags $ "create " ++ file
        unless (dryRun flags) $
          writeFile file $ unlines [ showField f | f@(_, vs) <- flds, not (null vs) ]
  register baseId
    [ ("name", [baseName]), ("version", [libVersion base]), ("id", [baseId]), ("key", [baseId])
    , ("exposed", ["True"])
    , ("exposed-modules", filter (not . isBundled) exported)
    , ("hidden-modules", modules (pkgOther pkg))
    , ("library-dirs", [pkgDir])
    , ("ld-options", pkgOptl pkg)
    ]
  forM_ libs $ \ l -> do
    let pid = libName l ++ "-" ++ libVersion l
    register pid
      [ ("name", [libName l]), ("version", [libVersion l]), ("id", [pid]), ("key", [pid])
      , ("exposed", ["True"])
      , ("exposed-modules", filter (isIn l) exported)
      , ("depends", [baseId])
      ]
  where
    showField (k, [v]) = k ++ ": " ++ v
    showField (k, vs)  = k ++ ":" ++ concatMap ("\n  " ++) vs

-- A [library] section of the config file.
data Library = Library
  { libName    :: String
  , libVersion :: String
  , libModules :: Maybe [String]    -- module prefixes, optional for base
  }
  deriving (Show)

getLibraries :: Config -> [Library]
getLibraries cnf = [ library kvs | ("library", kvs) <- cnf ]
  where
    library kvs =
      case [ k | (k, _) <- kvs, k `notElem` ["name", "version", "modules"] ] of
        [] -> Library { libName = field "name", libVersion = field "version"
                      , libModules = words <$> lookup "modules" kvs }
        ks -> error $ "Unknown keys in [library]: " ++ unwords ks
      where field k = fromMaybe (error $ "Missing key in [library]: " ++ k) $ lookup k kvs

checkPath :: Flags -> IO ()
checkPath flags = do
  path <- fromMaybe "" <$> lookupEnv "PATH"
  let paths = map norm (splitOn pathSep path)
      pathSep | target flags == "windows" = ";"
              | otherwise = ":"
      bin = instDir flags </> "bin"
      norm = map (\ c -> if c == '\\' then '/' else c)
  unless (norm bin `elem` paths) $
    putStrLn $ "Please add " ++ bin ++ " to your PATH"

foreign import capi "has_asm" has_asm :: Int

hasASM :: Bool
hasASM = has_asm /= 0

-- Use the assembly evaluator, eval_asm.S, for what is built here?
useAsm :: Flags -> Bool
useAsm flags = hasASM && get (cconf flags) "conf" /= "windows"

-- The C flag that turns off the assembly evaluator, when it is not used.
-- eval.c and the programs linked with it must agree on this.
asmFlags :: Flags -> [String]
asmFlags flags = ["-DWANT_ASM=0" | not (useAsm flags)]

-- Build a program from its generated C file.  It is linked with the eval.o
-- made by compileEval.  With extra flags (e.g., for PGO or -j on mhs),
-- eval.c has to be compiled with them, so then it is compiled here.
buildBin :: Flags -> FilePath -> String -> IO ()
buildBin flags dir pgm = do
  let src = "generated" </> pgm <.> ".c"
      dst = dir </> pgm <.> exeSuffix flags
      ccf = cconf flags
      rts = "src" </> "runtime"
      extra = [xflags flags | not (null (xflags flags))] ++
              ["-DJIT_DEFAULT=1" | jit flags && pgm == "mhs"]
      eval | null extra = evalObj
           | otherwise  = rts </> "eval.c"
  time ("buildBin " ++ pgm) $
   cc flags (extra ++ [get ccf "ccflags", "-I" ++ rts, "-I" ++ (rts </> get ccf "conf")] ++
             asmFlags flags ++
             [rts </> "main.c", eval] ++
             [rts </> "eval_asm.S" | useAsm flags] ++
             [src, get ccf "cclibs", getD ccf "-o" "cout" ++ dst])

mhsOut :: Flags -> [String] -> IO String
mhsOut flags args = do
  let exe = "bin" </> "mhs" <.> exeSuffix flags
  msg flags $ unwords (exe:args)
  if dryRun flags then
    return "MHSOUT\n"
   else
    readProcess exe args ""

-----

getD :: CConf -> Value -> Key -> Value
getD cconf def key = fromMaybe def $ lookup key cconf

get :: CConf -> Key -> Value
get cconf key = getD cconf (error $ "Cannot find " ++ key) key

-----

cc :: Flags -> [String] -> IO ()
cc flags args = do
  let cmd = unwords (get (cconf flags) "cc" : args)
  msg flags cmd
  unless (dryRun flags) $
    callCommand cmd

msg :: Flags -> String -> IO ()
msg flags s | not (quiet flags) = putStrLn s
            | otherwise         = return ()

-----

mkdir :: Flags -> FilePath -> IO ()
mkdir flags dir = do
  msg flags $ "mkdir " ++ dir
  unless (dryRun flags) $ do
    _ <- system $ "mkdir -p " ++ dir
    return ()
--    createDirectoryIfMissing True dir

machdep :: Flags -> FilePath -> IO ()
machdep flags name = do
  msg flags $ "create " ++ name
  big <- isBigEndian
  unless (dryRun flags) $
    writeFile name $ unlines
      [ "#define WORD_SIZE_IN_BITS " ++ show _wordSize
      , (if big then "#define" else "#undef") ++ " WORDS_BIGENDIAN"
      ]

isBigEndian :: IO Bool
isBigEndian = do
  let w :: Word
      w = if _wordSize == 32 then 0x01000002 else 0x0100000000000002
  p <- new w
  b <- peek (castPtr p :: Ptr Word8)
  return (b == 1)

copy :: Flags -> FilePath -> FilePath -> IO ()
copy flags src dst = do
  msg flags $ unwords ["cp", src, dst]
  unless (dryRun flags) $ do
    copyFileBS src dst
    copyPermissions src dst

copyDir :: Flags -> FilePath -> FilePath -> IO ()
copyDir flags src dst = do
  msg flags $ unwords ["cp -r", src, dst]
  let flags' = flags{ quiet = not (verbose flags) }
  mkdir flags dst
  let one file = do
        d <- doesDirectoryExist (src </> file)
        (if d then copyDir else copy) flags' (src </> file) (dst </> file)
  mapM_ one . filter (not . editorJunk) =<< listDirectory src

-- Files that editors leave behind: Emacs backups (foo~), auto-saves (#foo#),
-- and locks (.#foo, a link to nowhere).
editorJunk :: FilePath -> Bool
editorJunk f = "~" `isSuffixOf` f || ("#" `isPrefixOf` f && "#" `isSuffixOf` f) || ".#" `isPrefixOf` f

splitOn :: String -> String -> [String]
splitOn d = loop []
  where loop [] [] = []
        loop r [] = [reverse r]
        loop r s@(c:cs) | Just s' <- stripPrefix d s = reverse r : loop [] s'
                        | otherwise = loop (c:r) cs

macroExpand :: Flags -> String -> String
macroExpand flags = loop
  where loop [] = []
        loop ('%':cs) =
          let (mn, rest) = span nameChar cs
              nameChar c = isAlphaNum c || c == '_'
          in  fromMaybe "" (lookup mn (macros flags)) ++ loop rest
        loop (c:cs) = c : loop cs

-----

data Flags = Flags
  { target    :: String
  , dryRun    :: Bool
  , verbose   :: Bool
  , quiet     :: Bool
  , pgo       :: Bool
  , jit       :: Bool
  , macros    :: [(String, String)]
  , goals     :: [String]
  , confFile  :: FilePath
  , instDirM  :: Maybe FilePath
  -- The rest are for internal use
  , exeSuffix :: String
  , instDir   :: FilePath
  , cconf     :: CConf
  , version   :: String
  , conf      :: String
  , libraries :: [Library]
  , xflags    :: String
  }
  deriving (Show)

defaultFlags :: Flags
defaultFlags =
  Flags
    { target    = if _isWindows then "windows" else "unix"
    , dryRun    = False
    , verbose   = False
    , quiet     = False
    , pgo       = False
    , jit       = False
    , macros    = []
    , goals     = []
    , confFile  = "mhs.conf.in"
    , instDirM  = Nothing
    --
    , exeSuffix = undefined
    , instDir   = undefined
    , cconf     = undefined
    , version   = undefined
    , conf      = undefined
    , libraries = undefined
    , xflags    = ""
    }

decodeArgs :: Flags -> [String] -> Flags
decodeArgs f [] = f
decodeArgs f (arg:args) =
  case arg of
    "--help"           -> error usage
    "-v"               -> decodeArgs f{verbose = True} args
    "-q"               -> decodeArgs f{quiet = True} args
    "--dryrun"         -> decodeArgs f{dryRun = True} args
    "--pgo"            -> decodeArgs f{pgo = True} args
    "-j"               -> decodeArgs f{jit = True} args
    '-':'t':s          -> decodeArgs f{target = s} args
    '-':'i':s          -> decodeArgs f{instDirM = Just s} args
    '-':_              -> error $ "Unknown flag: " ++ arg ++ "\n" ++ usage
    _ | (m, '=':e) <- span (/= '=') arg
                       -> decodeArgs f{macros = macros f ++ [(m, e)]} args
      | otherwise      -> decodeArgs f{goals = goals f ++ [arg]} args

usage :: String
usage = "\ninstall [--help] [-v] [-j] [--dryrun] [--pgo] [-tTARGET] [-iDIR] [NAME=MACRO] [GOAL]\n"

copyFileBS :: FilePath -> FilePath -> IO ()
copyFileBS src dst = BS.readFile src >>= BS.writeFile dst

time :: String -> IO a -> IO a
time _ ioa | 0==0 = ioa
-- Time individual operations
time s ioa = do
  t1 <- getTimeMilli
  a <- ioa
  t2 <- getTimeMilli
  printf "***** %s %fs\n" s (fromIntegral (t2 - t1) / 1000)
  return a

-- Do Profile Guided Optimization
optMhs :: Flags -> IO ()
optMhs flags | not (pgo flags) = return ()
             | otherwise = do
  mpf <- pgoFlags flags
  case mpf of
    Nothing -> putStrLn "Not clang nor gcc, so no PGO"
    Just (genFlag, useFlag, merge) -> do
      putStrLn "*** Doing Profile Guided Optimization..."
      -- Build with flag to generate profile info
      buildBin flags{xflags = genFlag} "bin" "mhs"
      -- Copy to target location
      mhs <- cpbin flags "bin" "mhs"
      -- Invoke mhs, compiling itself
      let mhsArgs = ["-i", "-imhs", "-isrc", "MicroHs.Main"]
      msg flags $ unwords (mhs : mhsArgs)
      callProcess mhs mhsArgs
      -- Extra profile processing
      merge
      -- Compile again with profiling info
      buildBin flags{xflags = useFlag} "bin" "mhs"
      -- And install it again
      _ <- cpbin flags "bin" "mhs"
      return ()

pgoFlags :: Flags -> IO (Maybe (String, String, IO ()))
pgoFlags flags = do
  -- figure out which C compiler this is
  let c = get (cconf flags) "cc"
  out <- readProcess c ["--version"] ""
  -- The first line has the name gcc was invoked by, e.g., "cc (Ubuntu 13.3.0) 13.3.0",
  -- so look for the copyright line instead.
  if "Free Software Foundation" `isInfixOf` out then
    return $ Just ("-fprofile-generate -flto=auto", "-fprofile-use -flto=auto", return ())
   else if "clang" `isInfixOf` out then
    return $ Just ("-fprofile-generate -flto=full", "-fprofile-use=mhs.profdata -flto=full",
                   callCommand "llvm-profdata merge -output=mhs.profdata *.profraw")
   else
    return Nothing
