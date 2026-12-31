-- See LICENSE file for full license.
-- | A minimal language server for MicroHs.
-- It talks LSP over stdin/stdout and logs to stderr.
--
-- Supported:
--   diagnostics      (on open and save; also on every edit with --on-change)
--   hover            (type of a top level name in scope)
--   go to definition (of a top level name in scope)
--   completion       (top level names in scope)
module LSP.Main(main) where
import Control.Applicative
import Control.Exception
import Control.Monad(when)
import Data.Char(isAsciiUpper)
import Data.Either(fromRight)
import Data.IORef
import Data.List
import Data.Maybe
import System.Directory(doesFileExist)
import System.Environment(getArgs, lookupEnv)
import System.Exit
import System.FilePath
import System.IO
import System.IO.TimeMilli(getTimeMilli)
import MicroHs.Compile(Cache, getPaths, mhsVersion)
import MicroHs.Flags(Flags(..), defaultFlags)
import MicroHs.Ident(SLoc(..), isOperChar)
import MicroHs.List(splitColonPath)
import LSP.Cabal
import LSP.Check
import LSP.JSON
import LSP.Position
import LSP.Transport

data Options = Options {
  optOnChange :: Bool,     -- check on every edit, not only on open and save
  optVerbose  :: Int,      -- how much to log on stderr
  optSources  :: [FilePath], -- where to look for the sources of packages
  optFlags    :: Flags     -- compiler flags
  }

data Doc = Doc {
  docText    :: String,
  docSyms    :: Maybe Symbols,  -- from the last check that type checked
  docOthers  :: [String],       -- URIs of other files that the last check reported errors in
  docProject :: [FilePath]      -- source directories of this document's project
  }

data Server = Server {
  sOpts      :: Options,
  sBaseCache :: Cache,                  -- initial package/saved cache shared as baseline
  sCaches    :: [([FilePath], Cache)],  -- per-project compilation caches, keyed by source dirs
  sDocs      :: [(String, Doc)],        -- open documents, by URI
  sShutdown  :: Bool
  }

usage :: String
usage = "Usage: mhs-lsp [--on-change] [-v] [-iPATH] [-aPATH] [-CR[PATH]] [--lib-source=PATH]"

main :: IO ()
main = do
  args <- getArgs
  -- Find the libraries and packages the same way mhs does, except that there is no
  -- "." in the source path; each document adds its own source root instead.
  -- XXX The packageDbPath in mhs.conf is ignored.
  (mhsDir, srcs, mpkg) <- getPaths
  envPkg <- lookupEnv "MHSPKG"
  let flags0 = defaultFlags{ mhsdir = mhsDir
                           , srcPaths = filter (/= ".") srcs
                           , pkgPaths = maybe [] splitColonPath (envPkg <|> mpkg) }
  case decodeArgs (Options False 0 [] flags0) args of
    Left msg -> do
      hPutStrLn stderr msg
      exitWith (ExitFailure 2)
    Right opts -> do
      -- The compiler prints on stdout when verbose, and stdout is the LSP channel.
      let opts' = opts{ optFlags = (optFlags opts){ verbose = 0, loading = False } }
      cache <- initCache (optFlags opts')
      ref <- newIORef Server{ sOpts = opts', sBaseCache = cache, sCaches = [], sDocs = [], sShutdown = False }
      logMsg ref 1 $ "mhs-lsp " ++ mhsVersion ++ ", srcPaths=" ++ show (srcPaths (optFlags opts')) ++
                     ", pkgPaths=" ++ show (pkgPaths (optFlags opts'))
      serve ref

decodeArgs :: Options -> [String] -> Either String Options
decodeArgs o [] = Right o
decodeArgs o (a : as)
  | Just s <- stripPrefix "--lib-source=" a = decodeArgs o{ optSources = optSources o ++ splitColonPath s } as
decodeArgs o (a : as) =
  case a of
    "--on-change"   -> decodeArgs o{ optOnChange = True } as
    "--stdio"       -> decodeArgs o as     -- many clients pass this
    "-v"            -> decodeArgs o{ optVerbose = optVerbose o + 1 } as
    "-CR"           -> flag (\ f -> f{ readCache = True })
    '-':'C':'R':s   -> flag (\ f -> f{ readCache = True, cacheName = s })
    "-i"            -> flag (\ f -> f{ srcPaths = [] })
    '-':'i':s       -> flag (\ f -> f{ srcPaths = srcPaths f ++ splitColonPath s })
    "-a"            -> flag (\ f -> f{ pkgPaths = [] })
    '-':'a':s       -> flag (\ f -> f{ pkgPaths = pkgPaths f ++ splitColonPath s })
    _               -> Left ("mhs-lsp: unknown argument " ++ show a ++ "\n" ++ usage)
  where flag g = decodeArgs o{ optFlags = g (optFlags o) } as

logMsg :: IORef Server -> Int -> String -> IO ()
logMsg ref level msg = do
  v <- optVerbose . sOpts <$> readIORef ref
  when (level <= v) $ do
    hPutStrLn stderr ("mhs-lsp: " ++ msg)
    hFlush stderr

-- The compiler flags for a specific project (its own source dirs plus the base search path).
projectFlags :: Server -> [FilePath] -> Flags
projectFlags s proj = let f = optFlags (sOpts s) in f{ srcPaths = proj ++ (srcPaths f \\ proj) }

projectCache :: Server -> [FilePath] -> Cache
projectCache s proj = fromMaybe (sBaseCache s) (lookup proj (sCaches s))

setProjectCache :: [FilePath] -> Cache -> Server -> Server
setProjectCache proj c s = s{ sCaches = (proj, c) : filter ((/= proj) . fst) (sCaches s) }

-- Determine the project source directories for a file: the nearest .cabal's
-- hs-source-dirs if present, otherwise the module's own source root.
projectFor :: FilePath -> String -> IO [FilePath]
projectFor file text = do
  proj <- cabalSourceDirs file
  if not (null proj) then
    return proj
  else do
    root <- moduleSourceRoot file text
    return [root]

tryAll :: IO a -> IO (Either SomeException a)
tryAll = try

----------------------------------------------------------------
-- The message loop.  Messages are handled one at a time, in order.

serve :: IORef Server -> IO ()
serve ref = do
  mmsg <- readMessage stdin
  case mmsg of
    Nothing -> stop ref
    Just (Left err) -> do
      logMsg ref 0 err
      serve ref
    Just (Right msg) -> do
      continue <- dispatch ref msg
      if continue then serve ref else stop ref

stop :: IORef Server -> IO ()
stop ref = do
  s <- readIORef ref
  exitWith (if sShutdown s then ExitSuccess else ExitFailure 1)

send :: JSON -> IO ()
send = writeMessage stdout

dispatch :: IORef Server -> JSON -> IO Bool
dispatch ref msg =
  case (field "method" msg >>= getString, field "id" msg) of
    (Just "exit", _) -> return False
    (Just m, Just i) -> do
      r <- tryAll (request ref m params)
      case r of
        Right (Right res) -> send (JObject [jsonrpc, ("id", i), ("result", res)])
        Right (Left (code, err)) -> sendError i code err
        Left e -> do
          logMsg ref 0 (m ++ ": " ++ show e)
          sendError i (-32603) (show e)
      return True
    (Just m, Nothing) -> do
      r <- tryAll (notification ref m params)
      either (\ e -> logMsg ref 0 (m ++ ": " ++ show e)) return r
      return True
    (Nothing, _) -> return True   -- a response; we never send requests
  where
    params = fromMaybe JNull (field "params" msg)

jsonrpc :: (String, JSON)
jsonrpc = ("jsonrpc", JString "2.0")

sendError :: JSON -> Int -> String -> IO ()
sendError i code err =
  send (JObject [jsonrpc, ("id", i), ("error", JObject [("code", JInt (toInteger code)), ("message", JString err)])])

request :: IORef Server -> String -> JSON -> IO (Either (Int, String) JSON)
request ref m params =
  case m of
    "initialize"              -> return (Right initializeResult)
    "shutdown"                -> do modifyIORef ref (\ s -> s{ sShutdown = True }); return (Right JNull)
    "textDocument/hover"      -> Right <$> hover ref params
    "textDocument/definition" -> Right <$> definition ref params
    "textDocument/completion" -> Right <$> completion ref params
    _                         -> return (Left (-32601, "unsupported method " ++ m))

initializeResult :: JSON
initializeResult =
  JObject [ ("capabilities", JObject
              [ ("textDocumentSync", JObject [ ("openClose", JBool True)
                                             , ("change", JInt 1)    -- the whole text every time
                                             , ("save", JObject [("includeText", JBool False)]) ])
              , ("hoverProvider", JBool True)
              , ("definitionProvider", JBool True)
              , ("completionProvider", JObject []) ])
          , ("serverInfo", JObject [("name", JString "mhs-lsp"), ("version", JString mhsVersion)]) ]

notification :: IORef Server -> String -> JSON -> IO ()
notification ref m params =
  case m of
    "textDocument/didOpen" -> do
      let text = fromMaybe "" (path ["textDocument", "text"] params >>= getString)
      modifyIORef ref (\ s -> s{ sDocs = (uri, Doc text Nothing [] []) : filter ((/= uri) . fst) (sDocs s) })
      checkDoc ref uri
    "textDocument/didChange" ->
      -- With full synchronization the last change has the whole text.
      case path ["contentChanges"] params >>= getArray of
        Just cs@(_ : _) | Just text <- field "text" (last cs) >>= getString -> do
          modifyIORef ref (updateDoc uri (\ d -> d{ docText = text }))
          onChange <- optOnChange . sOpts <$> readIORef ref
          when onChange $ checkDoc ref uri
        _ -> return ()
    "textDocument/didSave" -> do
      -- A file changed on disk: validate each project's cache with its own search path,
      -- and re-check every open document.
      s <- readIORef ref
      caches' <- mapM (\ (proj, c) -> (,) proj <$> validate (projectFlags s proj) c) (sCaches s)
      writeIORef ref s{ sCaches = caches' }
      mapM_ (checkDoc ref . fst) (sDocs s)
    "textDocument/didClose" -> do
      s <- readIORef ref
      let others = maybe [] docOthers (lookup uri (sDocs s))
      writeIORef ref s{ sDocs = filter ((/= uri) . fst) (sDocs s) }
      mapM_ (\ u -> publish u []) (uri : others)
    _ -> return ()   -- initialized, $/cancelRequest, $/setTrace, ...
  where
    uri = fromMaybe "" (path ["textDocument", "uri"] params >>= getString)

updateDoc :: String -> (Doc -> Doc) -> Server -> Server
updateDoc uri f s = s{ sDocs = [ (u, if u == uri then f d else d) | (u, d) <- sDocs s ] }

----------------------------------------------------------------
-- Diagnostics

checkDoc :: IORef Server -> String -> IO ()
checkDoc ref uri = do
  s <- readIORef ref
  case lookup uri (sDocs s) of
    Just doc | ".hs" `isSuffixOf` file -> do
      t0 <- getTimeMilli
      -- Keep each project's source directories and compilation cache separate so
      -- modules with the same name in different projects do not collide.
      proj <- projectFor file (docText doc)
      res <- checkModule (projectFlags s proj) (projectCache s proj) file (docText doc)
      t1 <- getTimeMilli
      logMsg ref 1 $ "checked " ++ file ++ " in " ++ show (t1 - t0) ++ "ms, " ++ show (length (resDiags res)) ++ " errors"
      let openFiles = [ uriToPath u | (u, _) <- sDocs s ]
          diags = resDiags res
          here = [ d | d <- diags, diagFile d == file ]
          -- Errors in files that are open are reported by checking those files.
          elsewhere = nub [ diagFile d | d <- diags, diagFile d /= file, diagFile d `notElem` openFiles ]
          others = map pathToUri elsewhere
          gone = docOthers doc \\ others
          doc' = doc{ docSyms = resSymbols res <|> docSyms doc, docOthers = others, docProject = proj }
      modifyIORef ref (\ s' -> setProjectCache proj (resCache res) (updateDoc uri (const doc') s'))
      publish uri (map (diagJSON (docText doc)) here)
      mapM_ (\ f -> do text <- readFileSafe f
                       publish (pathToUri f) [ diagJSON text d | d <- diags, diagFile d == f ]) elsewhere
      mapM_ (\ u -> publish u []) gone
    _ -> return ()
  where file = uriToPath uri

publish :: String -> [JSON] -> IO ()
publish uri ds =
  send (JObject [ jsonrpc, ("method", JString "textDocument/publishDiagnostics")
                , ("params", JObject [("uri", JString uri), ("diagnostics", JArray ds)]) ])

diagJSON :: String -> Diag -> JSON
diagJSON text d =
  JObject [ ("range", diagRange text (diagLine d) (diagCol d))
          , ("severity", JInt 1)
          , ("source", JString "mhs")
          , ("message", JString (diagMsg d)) ]

-- The range of the token at an SLoc line and column.
diagRange :: String -> Int -> Int -> JSON
diagRange text l c
  | l == -1 = let n = max 0 (length (lines text) - 1)
                  e = indexToChar (lineOf text n) (length (lineOf text n))
              in  range n e n e
  | l <= 0 = range 0 0 0 (indexToChar (lineOf text 0) (length (lineOf text 0)))
  | otherwise = tokenRange text (l - 1) c

tokenRange :: String -> Int -> Int -> JSON
tokenRange text n c =
  let line = lineOf text n
      si = lexColToIndex line c
      ei = tokenEnd line si
  in  range n (indexToChar line si) n (indexToChar line ei)

range :: Int -> Int -> Int -> Int -> JSON
range l1 c1 l2 c2 = JObject [("start", pos l1 c1), ("end", pos l2 c2)]
  where pos l c = JObject [("line", JInt (toInteger l)), ("character", JInt (toInteger c))]

readFileSafe :: FilePath -> IO String
readFileSafe f = do
  r <- tryAll (do s <- readFile f; length s `seq` return s)
  return (fromRight "" r)

----------------------------------------------------------------
-- Hover, definition, completion

-- Find the document, the line, and the Char index of the position in a request.
withPosition :: IORef Server -> JSON -> (Doc -> Int -> String -> Int -> IO JSON) -> IO JSON
withPosition ref params k = do
  s <- readIORef ref
  let uri = fromMaybe "" (path ["textDocument", "uri"] params >>= getString)
      ln = fromMaybe 0 (path ["position", "line"] params >>= getInt)
      ch = fromMaybe 0 (path ["position", "character"] params >>= getInt)
  case lookup uri (sDocs s) of
    Nothing -> return JNull
    Just doc -> let line = lineOf (docText doc) ln in k doc ln line (charToIndex line ch)

hover :: IORef Server -> JSON -> IO JSON
hover ref params = withPosition ref params $ \ doc ln line i ->
  case (docSyms doc, identAt line i) of
    (Just syms, Just (name, si, ei)) | infos@(_ : _) <- lookupInfo syms name ->
      return $ JObject [ ("contents", JObject [("kind", JString "markdown"), ("value", JString (hoverText name infos))])
                       , ("range", range ln (indexToChar line si) ln (indexToChar line ei)) ]
    _ -> return JNull

hoverText :: String -> [Info] -> String
hoverText name infos =
  "```haskell\n" ++ concatMap sig infos ++ "```\n" ++ concatMap loc infos
  where
    pname = case reverse (takeWhile (/= '.') (reverse name)) of
              c : _ | isOperChar c -> "(" ++ name ++ ")"
              _ -> name
    sig i = case infoSpace i of
              SValue -> pname ++ " :: " ++ showType (infoType i) ++ "\n"
              SType  -> "type " ++ pname ++ " :: " ++ showType (infoType i) ++ "\n"
    loc i = "\n`" ++ infoQName i ++ "`" ++
            maybe "" (\ (SLoc f l _) -> " at " ++ takeFileName f ++ ":" ++ show l) (infoDef i) ++ "\n"

definition :: IORef Server -> JSON -> IO JSON
definition ref params = withPosition ref params $ \ doc _ line i ->
  case (docSyms doc, identAt line i) of
    (Just syms, Just (name, _, _)) -> do
      locs <- mapM (definedAt ref (docProject doc)) (lookupInfo syms name)
      return $ case catMaybes locs of
                 []  -> JNull
                 [l] -> l
                 ls  -> JArray ls
    _ -> return JNull

-- An LSP Location for where a name was defined, if the file can be found.
-- A module from a package has the file name it had when the package was built,
-- relative to the directory it was built in, e.g., ./Data/List.hs for base,
-- which is built in lib.  Look for it in the sources installed with the
-- package, in DIR/packages/base-VERSION/src, and in the --lib-source directories.
definedAt :: IORef Server -> [FilePath] -> Info -> IO (Maybe JSON)
definedAt ref proj i =
  case infoDef i of
    Nothing -> return Nothing
    Just loc@(SLoc f _ _) -> do
      s <- readIORef ref
      let dirs = case modulePackage (projectCache s proj) (infoModule i) of
                   Just pkg -> (dropExtension pkg </> "src") : optSources (sOpts s)
                   Nothing  -> "" : mhsdir (optFlags (sOpts s)) : proj
      location ref (if isAbsolute f then [f] else [ normalise (d </> f) | d <- dirs ]) loc

-- An LSP Location for an SLoc in the first of the files that exists.
location :: IORef Server -> [FilePath] -> SLoc -> IO (Maybe JSON)
location ref cands (SLoc _ l c) = do
  s <- readIORef ref
  found <- filterM' doesFileExist cands
  case found of
    [] -> return Nothing
    file : _ -> do
      let uri = pathToUri file
      text <- maybe (readFileSafe file) (return . docText) (lookup uri (sDocs s))
      return $ Just $ JObject [("uri", JString uri), ("range", tokenRange text (l - 1) c)]
  where
    filterM' _ [] = return []
    filterM' p (x : xs) = do b <- p x; r <- filterM' p xs; return (if b then x : r else r)

completion :: IORef Server -> JSON -> IO JSON
completion ref params = withPosition ref params $ \ doc _ line i -> do
  let pre = prefixAt line i
      upre = reverse (takeWhile (/= '.') (reverse pre))   -- XXX qualified names are completed as unqualified
      maxItems = 500
      cands = maybe [] (\ syms -> completions syms upre) (docSyms doc)
      items = take maxItems (sortOn (\ (s, _, _) -> s) cands)
      item (s, sp, t) =
        JObject [ ("label", JString s)
                , ("kind", JInt (case sp of
                                   SType -> 22                                  -- Struct
                                   SValue | (c : _) <- s, isAsciiUpper c -> 4        -- Constructor
                                          | otherwise -> 3))                    -- Function
                , ("detail", JString (showType t)) ]
  return $ JObject [ ("isIncomplete", JBool (length cands > maxItems))
                   , ("items", JArray (map item items)) ]
