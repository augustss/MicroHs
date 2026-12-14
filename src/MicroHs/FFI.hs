module MicroHs.FFI(makeFFI) where
import qualified Prelude(); import MHSPrelude
import Data.Char
import Data.List
import MicroHs.Desugar(LDef, JSKind(..), jsKind, jsAsync, repType)
import MicroHs.Error(mhsError)
import MicroHs.Exp
import MicroHs.Expr
import MicroHs.Flags
import MicroHs.Ident
import MicroHs.Names
--import Debug.Trace

-- The export table has (internal-name, external-name, external-type, is-javascript)
-- Returns the C code and the header for the exports.
makeFFI :: Flags -> [(Ident, Ident, CType, IsJavascript)] -> [IdentModule] -> [[LDef]] -> (String, String)
makeFFI _ forExps exclude dss =
  let ffiImports = nubBy eq [ (ie, n, cRep ie t, mn) | ds <- dss, (_, d) <- ds, Lit (LForImp mn ie n (CType t)) <- [get d] ]
                 where get (App _ a) = a   -- if there is no IO type, we have (App primPerform (LForImp ...))
                       get a = a
                       -- The same C function can be imported in several ways, each with its own FFI name.
                       eq (ie, n, _, _) (ie', n', _, _) = ffiName ie n == ffiName ie' n'
                       -- Only a call through a pointer needs the C types.
                       cRep ImpDynamic     t = t
                       cRep (ImpThread ie) t = cRep ie t
                       cRep _              t = repType t
      wrappers = [ t | (ImpWrapper, _, t, _) <- ffiImports]
      -- The runtime has the functions for its own imports.  It has none that makes the
      -- call on another OS thread, so there such an import uses the ordinary function.
      imps     = filter ((`notElem` exclude) . impModule) $ filter ((`notElem` runtimeFFI) . impName) ffiImports
      includes = nub [ inc | (ie, _, _, _) <- imps, ImpStatic iincs _ _ <- [unThread ie], inc <- iincs ]
      isJS (ImpJS _ _, _, _, _) = True
      isJS _ = False
      -- JavaScript imports are only compiled for emscripten, so other targets can still compile the code.
      jsGuard imp str = if isJS imp then "#if defined(__EMSCRIPTEN__)\n" ++ str ++ "\n#endif" else str
      jsincs   = if any isJS ffiImports then ["#if defined(__EMSCRIPTEN__)", "#include \"emscripten.h\"", "#endif"] else []
      mkSig (_, i, CType t, js) = let (as, ior) = getArrows t in mkExportSig js i as ior ++ ";"
      header = unlines
        ["#include <stdint.h>",
         "#if defined(__cplusplus)",
         "extern \"C\" {",
         "#endif",
         "void mhs_init(void);",
         intercalate "\n" $ map mkSig forExps,
         "#if defined(__cplusplus)",
         "}",
         "#endif"
        ]
  in
    if not (null wrappers) then mhsError "Unimplemented FFI feature: foreign import \"wrapper\"" else
    (unlines $
      jsincs ++
      map (\ fn -> "#include \"" ++ fn ++ "\"") includes ++
      (if any (\ (_, _, _, js) -> js) forExps then
         ["#if defined(__EMSCRIPTEN__)",
          "#include \"emscripten.h\"",
          "#else",
          "#define EMSCRIPTEN_KEEPALIVE",
          "#endif"]
       else []) ++
      map (\ imp -> jsGuard imp (mkHdr imp)) imps ++
      ["static const struct ffi_entry imp_table[] = {"] ++
      map (\ imp -> jsGuard imp (mkEntry imp)) imps ++
      ["{ 0,0 }",
       "};",
       "const struct ffi_entry *xffi_table = imp_table;"
      ] ++
      ["static struct ffe_entry exp_table[] = {"] ++
      map mkExport forExps ++
      ["  { 0,0 }",
       "};",
       "struct ffe_entry *xffe_table = exp_table;",
       "\n"
      ] ++ zipWith mkExportWrapper [0..] forExps
    , header)

mkExportSig :: IsJavascript -> Ident -> [EType] -> EType -> String
mkExportSig js n as ior =
  let outT = expTypeName js $ checkIO ior
      ins = zipWith (\ i a -> expTypeName js a ++ " _x" ++ show i) [1::Int ..] as
   in outT ++ " " ++ unIdent n ++ "(" ++ intercalate ", " ins ++ ")"

mkExport :: (Ident, Ident, CType, IsJavascript) -> String
mkExport (i, _, _, _) = "  { \"" ++ unIdent i ++ "\", 0 },"

mkExportWrapper :: Int -> (Ident, Ident, CType, IsJavascript) -> String
mkExportWrapper no (_, n, CType t, js) = unlines $
  let (as, ior) = getArrows t
      r = checkIO ior
      outT = expTypeName js r
      arg k a = "  mhs_from_" ++ expTypeHsName js a ++ "(ffe_alloc(), 0, _x" ++ show k ++ "); ffe_apply();"
      eval = if eqEType r ior then "ffe_eval()" else "ffe_exec()"
  in  [(if js then "EMSCRIPTEN_KEEPALIVE " else "") ++ mkExportSig js n as ior ++ " {",
       "  gc_check(" ++ show (2 * length as + 4) ++ ");",
       "  ffe_push(xffe_table[" ++ show no ++ "].ffe_value);" ]
      ++ zipWith arg [1::Int ..] as ++
      if isUnit r then
        [ "  (void)" ++ eval ++ ";",
          "  ffe_pop();",
          "}"
        ]
       else
        [ "  " ++ outT ++ " _res = mhs_to_" ++ expTypeHsName js r ++ "(" ++ eval ++ ", -1);",
          "  ffe_pop();",
          "  return _res;",
          "}"
        ]

impName :: (ImpEnt, String, EType, IdentModule) -> String
impName (_, s, _, _) = s

impModule :: (ImpEnt, String, EType, IdentModule) -> IdentModule
impModule (_, _, _, m) = m

mkEntry :: (ImpEnt, String, EType, IdentModule) -> String
mkEntry (ie, f, t, _) = "{ \"" ++ ffiName ie f ++ "\", " ++ ar ++ ", " ++ fun ++ "},"
  where (ar, fun) =
          case ie of
            ImpStatic _ IPtr _ -> ("0",            "mhs_addr_" ++ f)
            ImpThread _        -> (show (arity t), "mhsthr_" ++ f)
            ImpWrapper         -> undefined
            _                  -> (show (arity t), "mhs_" ++ f)

unThread :: ImpEnt -> ImpEnt
unThread (ImpThread ie) = ie
unThread ie = ie

mkMhsFun :: String -> String -> String
mkMhsFun fn = mkFun ("mhs_" ++ fn)

mkFun :: String -> String -> String
mkFun name body = "from_t " ++ name ++ "(int s) { " ++ body ++ "; }"

-- A call of a C function: the types of the arguments and of the result (they name
-- the mhs_to_ and mhs_from_ functions), and the C code of the call, given the
-- C code of the arguments.
type CCall = ([EType], EType, [String] -> String)

-- The function for a call that is made right away:
--   from_t mhs_f(int s) { return mhs_from_R(s, n, f(mhs_to_T0(s, 0), ...)); }
mkCall :: String -> CCall -> String
mkCall name (as, r, call) =
  let len = length as
      c = call (zipWith mkArg as [0..])
  in  mkFun name $
        if isUnit r then
          c ++ "; return mhs_from_Unit(s, " ++ show len ++ ")"
        else
          "return " ++ mkRet r len c

-- The function for a call that can be made on another OS thread, while the Haskell
-- thread waits (an import marked safe or interruptible), see mhs_ffi_call() in the
-- runtime.  The arguments and the result go via an array of C values, since only the
-- OS thread that runs Haskell can use mhs_to_ and mhs_from_:
--   static void mhsrun_f(union mhs_ffi_val *a) { a[n].i = f((intptr_t)a[0].i, ...); }
--   from_t mhsthr_f(int s) { union mhs_ffi_val a[n+1]; a[0].i = mhs_to_Int(s, 0); ...;
--                            mhs_ffi_call(mhsrun_f, a, n); return mhs_from_Int(s, n, (intptr_t)a[n].i); }
-- A runtime without WANT_THREADS gets the function of mkCall.
mkThreadCall :: String -> CCall -> String
mkThreadCall f cc@(as, r, call) =
  let n = length as
      slot, get :: EType -> Int -> String
      slot t i = "a[" ++ show i ++ "]." ++ m where (m, _, _) = slotOf t
      get t i = from ++ slot t i where (_, _, from) = slotOf t
      put :: EType -> Int -> String -> String
      put t i e = slot t i ++ " = " ++ (if null to then e else to ++ "(" ++ e ++ ")") where (_, to, _) = slotOf t
      c = call (zipWith get as [0..])
      run | isUnit r  = c
          | otherwise = put r n c
      res | isUnit r  = "mhs_from_Unit(s, " ++ show n ++ ")"
          | otherwise = mkRet r n (get r n)
      runName = "mhsrun_" ++ f
      name = "mhsthr_" ++ f
  in  "#if WANT_THREADS\n" ++
      "static void " ++ runName ++ "(union mhs_ffi_val *a) { " ++ run ++ "; }\n" ++
      mkFun name ("union mhs_ffi_val a[" ++ show (n + 1) ++ "]; " ++
                  concat (zipWith3 (\ t i e -> put t i e ++ "; ") as [0..] (zipWith mkArg as [0..])) ++
                  "mhs_ffi_call(" ++ runName ++ ", a, " ++ show n ++ "); " ++
                  "return " ++ res) ++ "\n" ++
      "#else\n" ++
      mkCall name cc ++ "\n" ++
      "#endif"

-- How a C value of the type is kept in a union mhs_ffi_val:
-- the member, the cast that stores it, and the cast that gets it back.
-- A member is 64 bits, so that all the bytes of a slot are those of its value.
slotOf :: EType -> (String, String, String)
slotOf t =
  case cTypeHsName t of
    "Float"  -> ("d", "", "(flt32_t)")
    "Double" -> ("d", "", "")
    "Int"    -> ("i", "", "(intptr_t)")
    "Int64"  -> ("i", "", "")
    "Word"   -> ("u", "", "(uintptr_t)")
    "Word64" -> ("u", "", "")
    "Ptr"    -> ("u", "(uintptr_t)", "(void *)(uintptr_t)")
    "FunPtr" -> ("u", "(uintptr_t)", "(HsFunPtr)(uintptr_t)")
    _        -> errorMessage (getSLoc t) $ "Not a valid C type: " ++ showEType t

checkIO :: EType -> EType
checkIO iot =
  case dropApp identIO iot of
    Nothing -> iot -- errorMessage (getSLoc iot) $ "foreign return type must be IO: " ++ showEType iot
    Just t  -> t

dropApp :: Ident -> EType -> Maybe EType
dropApp i (EApp (EVar i') t) | i == i' = Just t
dropApp _ _ = Nothing

isUnit :: EType -> Bool
isUnit (EVar unit) = unit == identUnit
isUnit _ = False

mkRet :: HasCallStack => EType -> Int -> String -> String
mkRet t n call = "mhs_from_" ++ cTypeHsName t ++ "(s, " ++ show n ++ ", " ++ call ++ ")"

mkArg :: EType -> Int -> String
mkArg t i = "mhs_to_" ++ cTypeHsName t ++ "(s, " ++ show i ++ ")"

mkJSArg :: EType -> Int -> String
mkJSArg t i = "mhs_to_" ++ jsTypeName t ++ "(s, " ++ show i ++ ")"

mkHdr :: (ImpEnt, String, EType, IdentModule) -> String
mkHdr (ImpStatic _ IPtr fn, f, iot, _) =
  let r = checkIO iot
      (s, _) =
        case dropApp identPtr r of
          Just t  -> ("", t)
          Nothing ->
            case dropApp identFunPtr r of
              Just t  -> ("(HsFunPtr)", t)
              Nothing -> errorMessage (getSLoc r) "foreign & must be Ptr/FunPtr"
      body = "return " ++ mkRet r 0 (s ++ "&" ++ fn)
  in  mkMhsFun ("addr_" ++ f) body
mkHdr (ImpStatic _ IFunc fn, f, t, _) = mkCall ("mhs_" ++ f) (staticCall fn t)
mkHdr (ImpThread (ImpStatic _ IFunc fn), f, t, _) = mkThreadCall f (staticCall fn t)
mkHdr (ImpDynamic, f, t, _) = mkCall ("mhs_" ++ f) (dynamicCall t)
mkHdr (ImpThread ImpDynamic, f, t, _) = mkThreadCall f (dynamicCall t)
mkHdr (ImpStatic _ IValue val, f, t, _) =
  let (as, ior) = getArrows t
      r = checkIO ior
      len = length as
      call = expandArgs t len (\ i -> mkArg (as !! i) i) val
      fcall =
        if isUnit r then
          call ++ "; return mhs_from_Unit(s, " ++ show len ++ ")"
        else
          "return " ++ mkRet r len call
  in  mkMhsFun f fcall
mkHdr (ImpJS _ s, f, ty, _) | s == "wrapper" || s == "wrapper sync" =
  -- foreign import javascript "wrapper [sync]" mk :: (JSVal -> ... -> IO r) -> IO JSVal
  -- Creates a JavaScript function that calls the Haskell function.
  let (as, ior) = getArrows ty
      bad msg = errorMessage (getSLoc ty) $ "foreign import javascript \"" ++ s ++ "\": " ++ msg
      fty = case as of
              [t] -> t
              _   -> bad "expected one function argument"
      (fas, fior) = getArrows fty
      fr = checkIO fior
      ret = case jsKind fr of
              KUnit  -> "0"
              KJSVal -> "1"
              _      -> bad "the function must return IO () or IO JSVal"
      sync = if s == "wrapper sync" then "1" else "0"
      n = length fas
      call = "EM_ASM_INT({ return Module.mhsjs.mkCallback($0, " ++ show n ++ ", " ++ sync ++ ", " ++ ret ++ ") }, mhs_to_HsStablePtr(s, 0))"
  in  if any ((/= KJSVal) . jsKind) fas then bad "the function arguments must be JSVal" else
      if jsKind (checkIO ior) /= KJSVal then bad "the result must be IO JSVal" else
      mkMhsFun f ("return mhs_from_JSVal(s, 1, " ++ call ++ ")")
mkHdr (ImpJS sf s, f, ty, _) =
  -- The JavaScript code becomes an EM_JS function, mhs_js_<f>, whose parameters are
  -- $1, $2, ... (so the code can use them directly), emitted into the output by
  -- emscripten like any other JavaScript in the program.  It is passed to MHS_EM_JS
  -- (mhsffi.h) as a C string, so the code need not consist of C tokens.
  -- The code is an expression or statements (with 'return'), see jsIsStatements.
  -- As in GHC's WebAssembly backend, an 'unsafe' import is synchronous, and a
  -- JavaScript exception in it is fatal.  Any other import ('safe', 'interruptible',
  -- or without a safety annotation, see MicroHs.Desugar.jsAsync) is asynchronous:
  -- the code runs as an async function (so it can use await) and the C function
  -- returns its Promise as a JSVal; the desugarer wraps the import so that the Haskell
  -- thread waits for the Promise (MicroHs.Desugar.jsAwait, the IO.jsawait primitive),
  -- which converts the result, or raises a JSException if the Promise is rejected.
  let (as, ior) = getArrows ty
      rt = checkIO ior
      rk = jsKind rt
      n = length as
      ixs = [0 .. n-1]
      param i = '$' : show (i + 1)
      -- A $k in the code that is not a parameter would be an undefined variable when the
      -- code runs.  In particular the parameters used to be $0, $1, ...: $0 is an error.
      -- A property name ($1.$0) is not a variable, and $01 is not $1.
      badParams = nub [ w | Word w@('$':ds@(_:_)) <- jsNoProps (map snd (jsTokens s)), all isDigit ds,
                            let k = foldl (\ a c -> a * 10 + digitToInt c) 0 ds, k < 1 || k > n || take 1 ds == "0" ]
      paramsAre | n == 0    = "the import has no arguments"
                | n == 1    = "the argument is $1"
                | otherwise = "the arguments are $1 .. $" ++ show n
      jsName = "mhs_js_" ++ f
      ctypeOf t =
        case jsKind t of
          KJSVal  -> "int"
          KBool   -> "int"
          KInt    -> "intptr_t"
          KWord   -> "uintptr_t"
          KDouble -> "double"
          KFloat  -> "double"
          KPtr    -> "void *"
          KUnit   -> "void"
      params = "(" ++ intercalate ", " [ ctypeOf t ++ " " ++ param i | (t, i) <- zip as ixs ] ++ ")"
      -- Convert the arguments in place.
      conv t i =
        case jsKind t of
          KJSVal -> param i ++ " = Module.mhsjs.getJSVal(" ++ param i ++ "); "
          KBool  -> param i ++ " = !!" ++ param i ++ "; "
          -- A wasm i32 arrives as a signed number, so a Word >= 2^31 would be negative.
          KWord  -> param i ++ " = " ++ param i ++ " >>> 0; "
          _      -> ""
      -- The code can use mhsjs, the JSVal table.
      convs = "var mhsjs = Module.mhsjs; " ++ concat (zipWith conv as ixs)
      -- The code as a function of no arguments; the newline ends a trailing // comment.
      async = jsAsync sf s
      asyncKw = if async then "async " else ""
      thunk = if jsIsStatements s then "(" ++ asyncKw ++ "() => {" ++ s ++ "\n})" else "(" ++ asyncKw ++ "() => (" ++ s ++ "\n))"
      value = thunk ++ "()"
      res =
        case rk of
          KUnit   -> value ++ "; return;"
          KJSVal  -> "return Module.mhsjs.newJSVal(" ++ value ++ ");"
          KBool   -> "return " ++ value ++ " ? 1 : 0;"
          _       -> "return " ++ value ++ ";"
      body
        -- The Promise of the async function; an exception in the argument conversion
        -- (e.g. a freed JSVal) becomes a rejected Promise, i.e. a JSException.
        | async =
            "try { " ++ convs ++ "return Module.mhsjs.newJSVal(" ++ value ++ "); }" ++
            " catch (e) { return Module.mhsjs.newJSVal(Promise.reject(e)); }"
        -- Synchronous (unsafe): a JavaScript exception is fatal.  It unwinds the C stack,
        -- so the runtime is marked as stopped (Module.mhsjs.fatal) before it propagates.
        | otherwise =
            "try { " ++ convs ++ res ++ " } catch (e) { throw Module.mhsjs.fatal(e); }"
      cret = if async then "int" else ctypeOf rt
      emjs = "MHS_EM_JS(" ++ cret ++ ", " ++ jsName ++ ", " ++ jsName ++ ", " ++ params ++ ", " ++ cString ("{ " ++ body ++ " }") ++ ")\n"
      cargs = intercalate ", " (zipWith mkJSArg as ixs)
      call = jsName ++ "(" ++ cargs ++ ")"
      ret r = case rk of
                KUnit -> "return mhs_from_Unit(s, " ++ show n ++ ")"
                _     -> "return mhs_from_" ++ jsTypeName rt ++ "(s, " ++ show n ++ ", " ++ r ++ ")"
      fbody =
        case rk of
          KUnit -> call ++ "; " ++ ret ""
          _     -> cret ++ " r = " ++ call ++ "; " ++ ret "r"
  in  if not (null badParams) then
        errorMessage (getSLoc ty) $ "foreign import javascript: " ++ intercalate ", " badParams ++
          " is not an argument: " ++ paramsAre ++
          (if any (all (== '0') . tail) badParams then " (they start at $1, not $0)" else "")
      else if async then
        emjs ++ mkMhsFun f ("int r = " ++ call ++ "; return mhs_from_JSVal(s, " ++ show n ++ ", r)")
      else
        emjs ++ mkMhsFun f fbody
mkHdr _ = undefined

-- Call the C function fn.
staticCall :: String -> EType -> CCall
staticCall fn t =
  let (as, ior) = getArrows t
  in  (as, checkIO ior, \ cas -> fn ++ "(" ++ intercalate ", " cas ++ ")")

-- Call the function pointer in the first argument with the other arguments.
-- The pointer is cast to the exact C type of the function.
dynamicCall :: EType -> CCall
dynamicCall t =
  let (ats, ior) = getArrows t
      (fpt, as) =
        case ats of
          fp : as' | Just ft <- dropApp identFunPtr fp
                   , let (fas, fr) = getArrows ft
                   , length fas == length as' && and (zipWith eqEType fas as') && eqEType fr ior
                   -> (fp, as')
          _ -> errorMessage (getSLoc t) $ "foreign import dynamic must have type FunPtr ft -> ft: " ++ showEType t
      r = checkIO ior
      cfun = cCallTypeName r ++ " (*)(" ++ (if null as then "void" else intercalate ", " (map cCallTypeName as)) ++ ")"
      call (cfp : cas) = "((" ++ cfun ++ ")" ++ cfp ++ ")(" ++ intercalate ", " cas ++ ")"
      call [] = undefined
  in  (fpt : map repType as, repType r, call)

-- Replace $1, $2, ... (up to $9) in the code of a "value" or javascript import
-- by the arguments, numbered from 1 as in GHC.  The function gets the argument
-- number counted from 0.  Any other $k is an error.
expandArgs :: EType -> Int -> (Int -> String) -> String -> String
expandArgs t len arg = expand
  where
    expand [] = []
    expand ('$':c:cs) | isDigit c =
      let k = digitToInt c
      in  if k < 1 || k > len then
            errorMessage (getSLoc t) $ "foreign import: $" ++ show k ++ " is not an argument: " ++ argsAre ++
              (if k == 0 then " (they start at $1, not $0)" else "")
          else
            arg (k - 1) ++ expand cs
    expand (c:cs) = c : expand cs
    argsAre | len == 0  = "the import has no arguments"
            | len == 1  = "the argument is $1"
            | otherwise = "the arguments are $1 .. $" ++ show len

-- Is the JavaScript code statements (a function body) rather than an expression?
-- Yes if, at the top level (outside brackets, strings and comments), it has a ';'
-- or the word 'return' (not as a property name, as in x.return), or it starts with
-- a word that only starts a statement.  Code that starts with 'function' or 'class'
-- is a function or class expression, unless more code follows, as in
-- "function f(x) { ... } f(1)".  For most code this is the same as trying it as an
-- expression first, and as statements if that is a syntax error.
jsIsStatements :: String -> Bool
jsIsStatements src =
  any (\ t -> t == Semi || t == Word "return") top ||
  case top of
    Word w : rest | w `elem` stmtWords -> True
                  | w `elem` ["function", "class"] -> any isWord (drop 1 (dropWhile (/= Close) rest))
    _ -> False
  where
    -- The top level tokens, without property names.
    top = jsNoProps [ t | (0, t) <- jsTokens src ]
    isWord (Word _) = True
    isWord _ = False
    stmtWords = ["if", "for", "while", "do", "switch", "try", "throw", "let", "const", "var",
                 "return", "break", "continue"]

-- Tokens without the property names (the x of .x).
jsNoProps :: [JSToken] -> [JSToken]
jsNoProps (Dot : Word _ : ts) = jsNoProps ts
jsNoProps (t : ts) = t : jsNoProps ts
jsNoProps [] = []

-- The tokens of JavaScript code that matter to jsIsStatements and the check of the
-- parameters, with their bracket depth: words, ';', '.', and the closing bracket
-- that gets back to the top level.  Strings, comments, and regular expressions are
-- skipped.  A '/' starts a regular expression where a value cannot end, i.e., at the
-- start, after an operator or one of ( , = : [ ! ? { } ;, and after a word like
-- 'return'; elsewhere (after a name, a number, a string, or a ')' or ']') it is a
-- division.  The Bool says if a regular expression can start.
jsTokens :: String -> [(Int, JSToken)]
jsTokens = tokens True 0
  where
    tokens :: Bool -> Int -> String -> [(Int, JSToken)]
    tokens _ _ [] = []
    tokens re d ('/':'/':cs) = tokens re d (dropWhile (/= '\n') cs)
    tokens re d ('/':'*':cs) = tokens re d (skipComment cs)
    tokens True d ('/':cs) = tokens False d (dropWhile isAlpha (skipRegExp False cs))
    tokens re d (c:cs)
      | isSpace c        = tokens re d cs
      | c `elem` "\"'`" = tokens False d (skipString c cs)
      | c `elem` "([{"   = tokens True (d + 1) cs
      | c `elem` ")]}"   = let d' = max 0 (d - 1)
                           in  (if d' == 0 then ((0, Close) :) else id) (tokens (c == '}') d' cs)
      | c == ';'         = (d, Semi) : tokens True d cs
      | c == '.'         = (d, Dot) : tokens False d cs
      | isAlpha c || c == '_' || c == '$' =
          case span (\ x -> isAlphaNum x || x == '_' || x == '$') (c:cs) of
            (w, r) -> (d, Word w) : tokens (w `elem` reWords) d r
      | isDigit c        = tokens False d cs
      | otherwise        = tokens True d cs
    -- The words after which an expression, so a regular expression, can follow.
    reWords = ["return", "typeof", "instanceof", "in", "of", "new", "delete", "void",
               "throw", "case", "do", "else", "yield", "await"]
    skipComment ('*':'/':cs) = cs
    skipComment (_:cs) = skipComment cs
    skipComment [] = []
    skipString q ('\\':_:cs) = skipString q cs
    skipString '`' ('$':'{':cs) = skipString '`' (skipSubst (0::Int) cs)
    skipString q (c:cs) | c == q = cs
                        | otherwise = skipString q cs
    skipString _ [] = []
    -- A substitution ${...} in a template literal is code, which can have brackets
    -- and strings (also template literals) of its own: skip to its closing bracket.
    skipSubst d ('}':cs) | d == 0 = cs
                         | otherwise = skipSubst (d - 1) cs
    skipSubst d ('{':cs) = skipSubst (d + 1) cs
    skipSubst d (c:cs) | c `elem` "\"'`" = skipSubst d (skipString c cs)
                       | otherwise = skipSubst d cs
    skipSubst _ [] = []
    -- A '/' inside [...] does not end the regular expression; the Bool says if we are inside.
    skipRegExp b ('\\':_:cs) = skipRegExp b cs
    skipRegExp False ('/':cs) = cs
    skipRegExp _ ('\n':cs) = cs   -- not a regular expression after all
    skipRegExp _ ('[':cs) = skipRegExp True cs
    skipRegExp _ (']':cs) = skipRegExp False cs
    skipRegExp b (_:cs) = skipRegExp b cs
    skipRegExp _ [] = []

data JSToken = Semi | Dot | Close | Word String
  deriving (Eq)

-- The C type of an argument or the result of a call through a pointer.
cCallTypeName :: EType -> String
cCallTypeName (EApp (EVar ptr) _) | ptr == identFunPtr = "HsFunPtr"
cCallTypeName (EVar i) | Just (c, _) <- lookup (unIdent i) cNewtypes = c
cCallTypeName t = cTypeName t

arity :: EType -> Int
arity = length . fst . getArrows

-- Use to construct 'foreign import/export ccall' wrapper.
cTypeHsName :: HasCallStack => EType -> String
cTypeHsName (EApp (EVar ptr) _t) | ptr == identPtr = "Ptr"
                                 | ptr == identFunPtr = "FunPtr"
cTypeHsName (EVar i) | Just c <- lookup (unIdent i) cHsTypes = c
cTypeHsName t = errorMessage (getSLoc t) $ "Not a valid C type: " ++ showEType t

cHsTypes :: [(String, String)]
cHsTypes =
  [ ("Primitives.Float",  "Float")
  , ("Primitives.Double", "Double")
  , ("Primitives.Int",    "Int")
  , ("Primitives.Int64",  "Int64")
  , ("Primitives.Word",   "Word")
  , ("Primitives.Word64", "Word64")
  , ("()",                "Unit")
  , ("System.IO.Handle",  "Ptr")
  ]

-- Foreign export type names; a javascript export also allows Bool.
expTypeName :: IsJavascript -> EType -> String
expTypeName True (EVar i) | unIdent i == "Data.Bool_Type.Bool" = "int"
expTypeName _ t = cTypeName t

expTypeHsName :: IsJavascript -> EType -> String
expTypeHsName True (EVar i) | unIdent i == "Data.Bool_Type.Bool" = "Bool"
expTypeHsName _ t = cTypeHsName t

-- Use to construct 'foreign export ccall' signature.
cTypeName :: EType -> String
cTypeName (EApp (EVar ptr) _t) | ptr == identPtr = "void*"
cTypeName (EVar i) | Just c <- lookup (unIdent i) cTypes = c
cTypeName t = errorMessage (getSLoc t) $ "Not a valid C type: " ++ showEType t

cTypes :: [(String, String)]
cTypes =
  [ ("Primitives.Float",  "float")
  , ("Primitives.Double", "double")
  , ("Primitives.Int",    "intptr_t")   -- value_t
  , ("Primitives.Int64",  "int64_t")
  , ("Primitives.Word",   "uintptr_t")  -- uvalue_t
  , ("Primitives.Word64", "uint64_t")
  , ("()",                "void")
  , ("System.IO.Handle",  "void*")
  ]

-- The name of the mhs_to_/mhs_from_ functions for a JavaScript argument or result type.
jsTypeName :: EType -> String
jsTypeName t =
  case jsKind t of
    KJSVal  -> "JSVal"
    KBool   -> "Bool"
    KInt    -> "Int"
    KWord   -> "Word"
    KDouble -> "Double"
    KFloat  -> "Float"
    KPtr    -> "Ptr"
    KUnit   -> errorMessage (getSLoc t) "() is not a valid JavaScript argument type"

-- A C string literal.
cString :: String -> String
cString str = '"' : concatMap esc str ++ "\""
  where esc '"'  = "\\\""
        esc '\\' = "\\\\"
        esc '?'  = "\\?"    -- so that JavaScript's ?? cannot form a trigraph
        esc c | c < ' ' || c == '\DEL' = '\\' : oct (fromEnum c)
              | otherwise = [c]
        oct n = [toEnum (fromEnum '0' + n `div` 64), toEnum (fromEnum '0' + (n `div` 8) `mod` 8), toEnum (fromEnum '0' + n `mod` 8)]

-- These are already in the runtime
runtimeFFI :: [String]
runtimeFFI = [
  "GETRAW", "GETTIMEMICRO", "GETBOOTTIMEMICRO", "acos", "add_FILE", "add_fd", "open", "add_utf8", "add_buf", "add_crlf",
  "asin", "atan", "atan2", "calloc", "closeb",
  "cos", "exp", "flushb", "fopen", "free", "getb", "getenv", "isattyb", "filesizeb", "islinux", "ismacos", "ismingw", "iswindows", "log", "malloc",
  "md5Array", "md5BFILE", "md5String", "memcpy", "memmove", "realloc", "strlen", "strcpy",
  "putb", "putchar", "sin", "sqrt", "system", "tan", "tmpname", "ungetb", "remove",
  "acosf", "asinf", "atanf", "atan2f", "cosf", "expf", "logf", "sinf", "sqrtf", "tanf",
  "scalbn", "scalbnf", "pow", "powf",
  "js_debug", "js_eval_run", "js_eval_call", "js_set_haskellCallback",
  "readb", "writeb",
  "peekPtr", "pokePtr", "pokeWord", "peekWord",
  "add_lz77_compressor", "add_lz77_decompressor", "lz77c",
  "add_lzma_compressor", "add_lzma_decompressor",
  "add_rle_compressor", "add_rle_decompressor",
  "add_base64_encoder", "add_base64_decoder",
  "add_bwt_compressor", "add_bwt_decompressor",
  "peek_uint8", "poke_uint8", "peek_uint16", "poke_uint16", "peek_uint32", "poke_uint32", "peek_uint64", "poke_uint64",
  "peek_int8", "poke_int8", "peek_int16", "poke_int16", "peek_int32", "poke_int32", "peek_int64", "poke_int64",
  "peek_char", "poke_char", "peek_schar", "poke_schar", "peek_uchar", "poke_uchar",
  "peek_ushort", "poke_ushort", "peek_short", "poke_short",
  "peek_uint", "poke_uint", "peek_int", "poke_int",
  "peek_ulong", "poke_ulong", "peek_long", "poke_long",
  "peek_ullong", "poke_ullong", "peek_llong", "poke_llong",
  "peek_size_t", "poke_size_t",
  "peek_flt32", "poke_flt32",
  "peek_flt64", "poke_flt64",
  "sizeof_char", "sizeof_short", "sizeof_int", "sizeof_long", "sizeof_llong", "sizeof_size_t",
  "opendir", "closedir", "readdir", "c_d_name", "chdir", "mkdir", "getcwd",
  "getcpu",
  "get_mem", "openb_rd_mem", "openb_wr_mem",
  "new_mpz", "mpz_abs", "mpz_add", "mpz_and", "mpz_cmp", "mpz_get_d", "mpz_get_f",
  "mpz_get_si", "mpz_init_set_si", "mpz_init_set_ui",
  "mpz_ior",
  "mpz_mul", "mpz_mul_2exp", "mpz_neg", "mpz_popcount", "mpz_sub", "mpz_fdiv_q_2exp",
  "mpz_tdiv_qr", "mpz_tstbit", "mpz_xor",
  "mpz_get_si64", "mpz_init_set_si64", "mpz_init_set_ui64",
  "mpz_log2",
  "want_gmp",
  "want_imath",
  "gettimeofday",
  "E2BIG", "EACCES", "EADDRINUSE", "EADDRNOTAVAIL", "EADV", "EAFNOSUPPORT", "EAGAIN",
  "EALREADY", "EBADF", "EBADMSG", "EBADRPC", "EBUSY", "ECHILD", "ECOMM", "ECONNABORTED",
  "ECONNREFUSED", "ECONNRESET", "EDEADLK", "EDESTADDRREQ", "EDIRTY", "EDOM", "EDQUOT",
  "EEXIST", "EFAULT", "EFBIG", "EFTYPE", "EHOSTDOWN", "EHOSTUNREACH", "EIDRM", "EILSEQ",
  "EINPROGRESS", "EINTR", "EINVAL", "EIO", "EISCONN", "EISDIR", "ELOOP", "EMFILE", "EMLINK",
  "EMSGSIZE", "EMULTIHOP", "ENAMETOOLONG", "ENETDOWN", "ENETRESET", "ENETUNREACH",
  "ENFILE", "ENOBUFS", "ENODATA", "ENODEV", "ENOENT", "ENOEXEC", "ENOLCK", "ENOLINK",
  "ENOMEM", "ENOMSG", "ENONET", "ENOPROTOOPT", "ENOSPC", "ENOSR", "ENOSTR", "ENOSYS",
  "ENOTBLK", "ENOTCONN", "ENOTDIR", "ENOTEMPTY", "ENOTSOCK", "ENOTSUP", "ENOTTY", "ENXIO",
  "EOPNOTSUPP", "EPERM", "EPFNOSUPPORT", "EPIPE", "EPROCLIM", "EPROCUNAVAIL",
  "EPROGMISMATCH", "EPROGUNAVAIL", "EPROTO", "EPROTONOSUPPORT", "EPROTOTYPE",
  "ERANGE", "EREMCHG", "EREMOTE", "EROFS", "ERPCMISMATCH", "ERREMOTE", "ESHUTDOWN",
  "ESOCKTNOSUPPORT", "ESPIPE", "ESRCH", "ESRMNT", "ESTALE", "ETIME", "ETIMEDOUT",
  "ETOOMANYREFS", "ETXTBSY", "EUSERS", "EWOULDBLOCK", "EXDEV",
  "errno",
  "strerror_r",
  "environ",
  "get_executable_path",
  "setenv", "unsetenv",
  "set_permissions", "get_permissions", "get_file_size",
  "get_file_mtime", "get_file_atime",
  "rmdir", "rename_path", "canon_path",
  "F_SETFL", "O_NONBLOCK", "SOL_SOCKET", "SO_DEBUG", "SO_ERROR", "SO_REUSEADDR", "SO_TYPE",
  "accept", "bind", "close", "connect", "fcntl", "getsockopt", "listen", "recv", "send", "setsockopt", "socket"
  ]

{-
-- lib/ modules that use foreign import
libImports :: [String]
libImports = [
  "Data.Integer_Type",
  "Data.Integer.Internal",
  "System.Process",
  "System.Environment",
  "System.Compress.ByteString",
  "System.Compress",
  "System.IO.TimeMilli",
  "System.IO.Open",
  "System.IO.Transducers",
  "System.IO.MD5",
  "System.IO.Base",
  "System.IO.StringHandle",
  "System.IO.Internal",
  "System.IO.Serialize",
  "System.CPUTime",
  "System.Directory",
  "System.Cmd",
  "Data.ByteString",
  "Data.Double",
  "Data.Float",
  "Foreign.Marshal.Utils",
  "Foreign.Marshal.Alloc",
  "Foreign.Storable",
  "Foreign.C.Error",
  "Primitives"
  ]
-}
