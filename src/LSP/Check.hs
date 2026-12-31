-- See LICENSE file for full license.
-- | The interface to the compiler: check a module and look up names.
module LSP.Check(
  Diag(..),
  Result(..),
  Symbols,
  Space(..),
  Info(..),
  initCache,
  validate,
  checkModule,
  moduleSourceRoot,
  lookupInfo,
  modulePackage,
  completions,
  showType,
  ) where
import Control.Exception
import Data.List
import Data.Maybe
import System.Directory(doesFileExist)
import System.FilePath
import MicroHs.Compile(Cache, compileModuleCached, compileModuleP, compileToCombinators,
                       addPreludeImport, validateCache, getCached, loadEmbedded, deleteFromCache, deleteBoot, moduleToFile)
import MicroHs.CompileCache(lookupCache, lookupBoot, getImportDeps, getBootDeps, getCompMdls, getPathPkgs)
import MicroHs.Error(MhsError, errLoc, formatMhsError)
import MicroHs.Expr(EModule(..), EDef(Import), ImportSpec(..), ImpType(..), Expr(EVar, ECon, EApp, EForall), EType,
                    IdKind(..), conIdent, showEType, getImplies, getSLoc)
import MicroHs.Flags(Flags(..))
import MicroHs.Ident(Ident, SLoc(..), mkIdent, unIdent, slocIdent, isNoSLoc, isHiddenIdent, isIdentChar, dummyIdent, qualOf)
import MicroHs.Package(packageModules)
import MicroHs.Parse(parse, pTop)
import MicroHs.StateIO(execStateIO, runStateIO)
import MicroHs.SymTab(Entry(..), STLookup(..), stLookupST, stKeysGlbU)
import MicroHs.TypeCheck(Symbols, tModuleName)

-- | A diagnostic.  The line and column are as in an SLoc:
-- line 0 means no location, line -1 means end of file.
data Diag = Diag {
  diagFile :: FilePath,
  diagLine :: Int,
  diagCol  :: Int,
  diagMsg  :: String
  }

data Result = Result {
  resCache   :: Cache,            -- the compilation cache, with the imported modules added
  resRoot    :: Maybe FilePath,   -- the source root of the module, if it parsed
  resDiags   :: [Diag],           -- errors; the compiler stops at the first one
  resSymbols :: Maybe Symbols     -- the symbol tables, if the module type checked
  }

-- | The starting cache: an optional saved cache, and the packages embedded in the binary.
initCache :: Flags -> IO Cache
initCache flags = getCached flags >>= loadEmbedded flags

-- | Remove modules whose source has changed, and the modules that import them, from the cache.
validate :: Flags -> Cache -> IO Cache
validate = validateCache

-- | Determine the source root of a module from its file path and text,
-- falling back to the file's directory if it does not parse.
moduleSourceRoot :: FilePath -> String -> IO FilePath
moduleSourceRoot file text = do
  rparse <- try (evaluate (parse pTop file text))
  case rparse of
    Right (Right (EModule mn _ _)) -> return (sourceRoot file (unIdent mn))
    Left (_ :: SomeException)      -> return (takeDirectory file)
    _                              -> return (takeDirectory file)

-- | Check the text of a module.
-- The modules it imports are compiled (from disk, or from packages) and added to the cache.
-- The module itself is never added to the cache, since it is being edited.
checkModule :: Flags -> Cache -> FilePath -> String -> IO Result
checkModule flags0 cache0 file text = do
  rparse <- try (evaluate (parse pTop file text))
  case rparse of
    Left e                        -> return (Result cache0 Nothing [errDiag file e] Nothing)
    Right (Left err)              -> return (Result cache0 Nothing [errDiag file (toException err)] Nothing)
    Right (Right mdl@(EModule mn _ _)) -> do
      let root = sourceRoot file (unIdent mn)
          flags = flags0{ srcPaths = root : filter (/= root) (srcPaths flags0) }
          amdl@(EModule _ _ defs) = addPreludeImport (noImplicitPrelude flags) mdl
          imports = [ (it, m) | Import (ImportSpec it _ m _ _) <- defs ]
          -- A version of this module in the cache (compiled from disk because some other
          -- module imported it) is stale, and its instances would clash with the ones in the text.
          -- Also evict any cached module whose source path now resolves to a different file
          -- under flags (e.g. a module with the same name in another project or component).
      cache1 <- invalidateMoved flags (invalidate mn cache0)
      (cache2, mimpErr) <- compileImports flags cache1 imports
      case mimpErr of
        Just (m, e) -> return (Result cache2 (Just root) (importDiags file m e) Nothing)
        Nothing -> do
          r <- try $ do
            (((dmdl, syms, _, _, _), _), _) <- runStateIO (compileModuleP flags ImpNormal amdl) cache2
            -- Type checking is lazy, so force everything to get the errors here.
            _ <- evaluate (compileToCombinators dmdl)
            return syms
          case r of
            Left e     -> return (Result cache2 (Just root) [errDiag file e] Nothing)
            Right syms -> return (Result cache2 (Just root) [] (Just syms))

-- Compile the imports one at a time, so the ones that work stay in the cache.
compileImports :: Flags -> Cache -> [(ImpType, Ident)] -> IO (Cache, Maybe (Ident, SomeException))
compileImports _ cache [] = return (cache, Nothing)
compileImports flags cache ((it, m) : ims) = do
  r <- try (execStateIO (compileModuleCached flags it m) cache)
  case r of
    Left e       -> return (cache, Just (m, e))
    Right cache' -> compileImports flags cache' ims

-- Remove a module (normal or boot), and everything that imports it, from the cache.
invalidate :: Ident -> Cache -> Cache
invalidate mn cache
  | isJust (lookupCache mn cache) || isJust (lookupBoot mn cache) =
      foldr invalidate (deleteBoot mn (deleteFromCache mn cache)) importers
  | otherwise = cache
  where importers = [ m | (m, imps) <- getImportDeps cache ++ getBootDeps cache, mn `elem` imps ]

-- Evict any cached compiled or boot module whose resolved file path under flags
-- differs from the file it was originally compiled from.
invalidateMoved :: Flags -> Cache -> IO Cache
invalidateMoved flags cache = do
  let dirs = srcPaths flags
      check suf c tm = do
        let mn = tModuleName tm
            SLoc cachedPath _ _ = getSLoc mn
        if null cachedPath then
          return c
        else do
          mfound <- findFirst dirs (moduleToFile mn <.> suf)
          case mfound of
            Just p | normalise p == normalise cachedPath -> return c
            _                                            -> return (invalidate mn c)
  cache1 <- foldM' (check "hs") cache (getCompMdls cache)
  let bootMdls = mapMaybe (`lookupBoot` cache1) (map fst (getBootDeps cache1))
  foldM' (check "hs-boot") cache1 bootMdls
  where
    findFirst [] _ = return Nothing
    findFirst (d : ds) fn = do
      let p = d </> fn
      ex <- doesFileExist p
      if ex then return (Just p) else findFirst ds fn
    foldM' _ acc [] = return acc
    foldM' f acc (x : xs) = f acc x >>= \ acc' -> foldM' f acc' xs

-- The directory that imports are found relative to: for module A.B.C in /x/y/A/B/C.hs it is /x/y.
sourceRoot :: FilePath -> String -> FilePath
sourceRoot file mname =
  let dir = takeDirectory file
      quals = drop 1 (reverse (splitDots mname))
      rdirs = reverse (splitDirectories dir)
  in  if quals `isPrefixOf` rdirs then joinPath (reverse (drop (length quals) rdirs)) else dir
  where
    splitDots s = case break (== '.') s of
                    (a, _ : b) -> a : splitDots b
                    (a, [])    -> [a]

-- An error in an imported module is reported where it is, and at the import.
importDiags :: FilePath -> Ident -> SomeException -> [Diag]
importDiags file m e =
  let d = errDiag file e
      SLoc _ l c = slocIdent m
      where_ | diagLine d > 0 = diagFile d ++ ":" ++ show (diagLine d) ++ ":" ++ show (diagCol d)
             | otherwise      = diagFile d
  in  if diagFile d == file then
        [d]
      else
        [d, Diag file l c ("in imported module " ++ unIdent m ++ ", " ++ where_ ++ ":\n" ++ diagMsg d)]

errDiag :: FilePath -> SomeException -> Diag
errDiag file e =
  case asMhsError e of
    Just err ->
      let msg = afterError (formatMhsError False err) in
      case errLoc err of
        Just (SLoc f l c) -> Diag (if null f then file else f) l c msg
        Nothing           -> Diag file 0 0 msg
    Nothing -> Diag file 0 0 (show e)
  where
    -- formatMhsError starts with "FILE:LINE:COL: error: ", which the editor shows in its own way.
    afterError s = fromMaybe s (after "error: " s)
    after pat s | pat `isPrefixOf` s = Just (drop (length pat) s)
    after _ [] = Nothing
    after pat (_ : s) = after pat s

asMhsError :: SomeException -> Maybe MhsError
asMhsError = fromException

----------------------------------------------------------------
-- Looking up names in the symbol tables of a checked module.
-- These are the top level names in scope, so local variables are not found.

data Space = SValue | SType
  deriving (Eq)

data Info = Info {
  infoSpace :: Space,
  infoQName :: String,       -- the qualified name
  infoModule :: String,      -- the module it was defined in
  infoType  :: EType,        -- the type of a value, the kind of a type
  infoDef   :: Maybe SLoc    -- where it was defined
  }

lookupInfo :: Symbols -> String -> [Info]
lookupInfo (tys, vals) name =
  map (info SValue) (entries vals) ++ map (info SType) (entries tys)
  where
    entries st = case stLookupST (mkIdent name) st of
                   STNone     -> []
                   STOne e    -> [e]
                   STMany es  -> es
    info sp (Entry e t) =
      let mi = entryIdent e
          loc = slocIdent <$> mi
      in  Info sp (maybe name unIdent mi) (maybe "" (unIdent . qualOf) mi) t
               (if maybe True isNoSLoc loc then Nothing else loc)

-- | The file of the package a module was loaded from, if it came from one.
modulePackage :: Cache -> String -> Maybe FilePath
modulePackage cache m =
  listToMaybe [ fp | (fp, pkg) <- getPathPkgs cache, mkIdent m `elem` packageModules pkg ]

entryIdent :: Expr -> Maybe Ident
entryIdent (EVar i) = Just i
entryIdent (ECon c) = Just (conIdent c)
entryIdent (EApp f _) = entryIdent f
entryIdent _ = Nothing

-- | Names that start with the prefix.
completions :: Symbols -> String -> [(String, Space, EType)]
completions (tys, vals) pre =
  [ (s, SValue, t) | (s, t) <- cands vals ] ++ [ (s, SType, t) | (s, t) <- cands tys ]
  where
    cands st = [ (s, t) | i <- stKeysGlbU st, not (isHiddenIdent i)
                        , let s = unIdent i, pre `isPrefixOf` s, ok s
                        , Entry _ t <- take 1 (entries i st) ]
    entries i st = case stLookupST i st of
                     STNone    -> []
                     STOne e   -> [e]
                     STMany es -> es
    ok s@(c : _) = isIdentChar c && '$' `notElem` s
    ok [] = False

-- | Show a type without the outer foralls and the kinds, like :type in mhsi.
showType :: EType -> String
showType = showEType . noKinds . strip
  where
    strip (EForall _ _ t) = strip t
    strip t@(EApp f t') | Just _ <- getImplies t = EApp f (strip t')
    strip t = t
    noKinds (EForall q vks t) = EForall q [ IdKind i (EVar dummyIdent) | IdKind i _ <- vks ] (noKinds t)
    noKinds (EApp f a) = EApp (noKinds f) (noKinds a)
    noKinds t = t
