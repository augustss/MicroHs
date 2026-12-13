module MicroHs.Deriving(deriveStrat, expandField, expandSyn, expandSyn', expandTup, expandTup', classSetNames, mkGetName, getPrefix, etaReduce, mkTypeableInst, newtypeArg) where
import qualified Prelude(); import MHSPrelude
import Control.Monad
import Data.Char
import Data.Function
import Data.List
import Data.Maybe(fromMaybe, maybeToList)
import MicroHs.Builtin
import MicroHs.Error(mhsError)
import MicroHs.Expr
import MicroHs.Fixity(defaultFixity)
import MicroHs.Ident
import qualified MicroHs.IdentMap as M
import MicroHs.List
import MicroHs.Names
import MicroHs.TCMonad
--import Debug.Trace

-- Deriving runs when types level names are resolved, but not value level names.
-- To get access to names that might not be in scope, the module Mhs.Builtin
-- re-exports all names needed here.  This module is automagically imported as B@
-- Generated names should be like
--   type/class names fully qualified
--   method names (on lhs) unqualified
--   constructor names in the derived type unqualified
--   all other names should be qualified with B@

deriveStrat :: StandM -> Bool -> LHS -> [Constr] -> DerStrategy -> (Int, EConstraint) -> T [EDef]
deriveStrat mctx newt lhs cs strat (narg, acls) =  -- narg is the number of arguments that need eta reducing
--  trace ("deriveStrat " ++ show (mctx, newt, lhs, cs, strat, narg, cls)) $
  let c = cs!!0; cls = dropForallContext acls in
  case strat of
    DerNone | newt && useNewt cls -> maybe (deriveNoHdr mctx narg lhs cs  cls)
                                           (newtypeDerVia mctx narg lhs c acls)
                                           (getViaM narg lhs c)
            | otherwise           -> deriveNoHdr mctx narg lhs cs  cls
    DerStock                      -> deriveNoHdr mctx narg lhs cs  cls
    DerNewtype | newt             -> newtypeDerVia mctx narg lhs c acls =<< getVia narg lhs c
    DerAnyClass                   -> anyclassDer mctx narg lhs     cls
    DerVia via                    -> newtypeDer  mctx narg lhs  c acls via
    _                             -> cannotDerive lhs cls
  -- A tuple head (class set) yields the tuple constructor from getAppCon, which is
  -- never in this list, so class sets always take the newtype-deriving path.
  where useNewt d = unIdent (getAppCon d) `notElem`
          ["Data.Data_Class.Data", "Data.Typeable.Typeable", "GHC.Generics.Generic", "GHC.Generics.Generic1",
           "Language.Haskell.TH.Syntax.Lift", "Text.Read.Internal.Read", "Text.Show.Show"]

type DeriverT = Int -> LHS -> [Constr] -> EConstraint -> T [EDef]
type Deriver = StandM -> DeriverT
-- StandM is
--   Nothing for regular deriving
--   Just (instance-context, qualified-type-name) for standalone
type StandM = Maybe (EConstraint, Ident)

derivers :: [(String, Deriver)]
derivers =
  [("Data.Bounded.Bounded",            derBounded)
  ,("Data.Enum_Class.Enum",            derEnum)
  ,("Data.Data_Class.Data",            derData)
  ,("Data.Eq.Eq",                      derEq)
  ,("Data.Foldable.Foldable",          derFoldable)
  ,("Data.Functor.Functor",            derFunctor)
  ,("Data.Ix.Ix",                      derIx)
  ,("Data.Ord.Ord",                    derOrd)
  ,("Data.Traversable.Traversable",    derTraversable)
  ,("Data.Typeable.Typeable",          derTypeable)
  ,("GHC.Generics.Generic",            derGeneric)
  ,("GHC.Generics.Generic1",           derGeneric1)
  ,("Language.Haskell.TH.Syntax.Lift", derLift)
  ,("Text.Read.Internal.Read",         derRead)
  ,("Text.Show.Show",                  derShow)
  ]

deriveNoHdr :: StandM -> DeriverT
deriveNoHdr mctx narg lhs cs d = do
  --traceM ("deriveNoHdr " ++ show (narg, lhs, d))
  case getDeriver d of
    Just f -> f mctx narg lhs cs d
    _      -> cannotDerive lhs d

getDeriver :: EConstraint -> Maybe Deriver
getDeriver d = lookup (unIdent $ getAppCon d) derivers

{-
derNotYet :: Deriver
derNotYet _ _ _ _ d = do
  notYet d
  return []

notYet :: EConstraint -> T ()
notYet d =
  traceM ("Warning: cannot derive " ++ show d ++ " yet, " ++ showSLoc (getSLoc d))
-}

-- We will never have Template Haskell, but we pretend we can derive Lift for it.
derLift :: Deriver
derLift _ _ _ _ _ = return []

-- Get the name of the module where the type is defined.
-- For regular deriving it's the current module, for standalone it's elsewhere.
getDefModuleName :: StandM -> T IdentModule
getDefModuleName mctx = maybe (gets moduleName) (pure . qualOf . snd) mctx

-- Get a fixity lookup function.
-- The fixity table has qualified names as keys, so qualify first.
getFixLookup :: StandM -> T (Ident -> Fixity)
getFixLookup mctx = do
  mn <- getDefModuleName mctx
  fxt <- gets fixTable
  pure $ \ i -> fromMaybe defaultFixity (M.lookup (qualIdent mn i) fxt)

--------------------------------------------

expandField :: EDef -> T [EDef]
expandField def@(Data    lhs cs ds) | not (doNotDerive ds) = (++ [def]) <$> genHasFields lhs cs
expandField def@(Newtype lhs  c ds) | not (doNotDerive ds) = (++ [def]) <$> genHasFields lhs [c]
expandField def                                            = return [def]

genHasFields :: LHS -> [Constr] -> T [EDef]
genHasFields lhs cs = do
  let -- filter out fields with existential variables, the selector type makes no sense for there.
      fldtys = nubBy ((==) `on` fst) [ (fld, ty)
                                     | Constr evks _ _ _ (Right fs) <- cs
                                     , let evs = map idKindIdent evks  -- existential variables
                                     , (fld, (_, ty)) <- fs
                                     , null (freeTyVars [ty] `intersect` evs) ]
  concat <$> mapM (genHasField lhs cs) fldtys

genHasField :: LHS -> [Constr] -> (Ident, EType) -> T [EDef]
genHasField (tycon, iks) cs (fld, fldty) = do
  mn <- gets moduleName
  let loc = getSLoc tycon
      qtycon = qualIdent mn tycon
      eFld = EVar fld
      ufld = unIdent fld
      undef = mkExn loc ufld "recSelError"
      iHasField = mkIdentSLoc loc nameHasField
      iSetField = mkIdentSLoc loc nameSetField
      igetField = mkIdentSLoc loc namegetField
      isetField = mkIdentSLoc loc namesetField
      hdrGet = eForall iks $ eApp3 (EVar iHasField)
                                   (ELit loc (LStr ufld))
                                   (eApps (EVar qtycon) (map (EVar . idKindIdent) iks))
                                   fldty
      hdrSet = eForall iks $ eApp3 (EVar iSetField)
                                   (ELit loc (LStr ufld))
                                   (eApps (EVar qtycon) (map (EVar . idKindIdent) iks))
                                   fldty
      conEqnGet (Constr _ _ c _ (Left ts))   = eEqn [eApps (EVar c) (map (const eDummy) ts)] undef
      conEqnGet (Constr _ _ c _ (Right fts)) = eEqn [conApp] $ if fld `elem` fs then rhs else undef
        where fs = map fst fts
              conApp = eApps (EVar c) (map EVar fs)
              rhs = eFld
      conEqnSet (Constr _ _ c _ (Left ts))   = eEqn [eDummy, eApps (EVar c) (map (const eDummy) ts)] undef
      conEqnSet (Constr _ _ c _ (Right fts)) = eEqn [eDummy, conApp] $ if fld `elem` fs then rhs else undef
        where fs = map fst fts
              conApp = eApps (EVar c) (map EVar fs)
              rhs = eLam [eFld] conApp
      getName = mkGetName tycon fld

      -- XXX A hack, we can't handle forall yet.
      validType EForall{} = False
      validType _ = True

  pure $ [ Sign [getName] $ eForall iks $ lhsToType (qtycon, iks) `tArrow` fldty
         , Fcn getName $ map conEqnGet cs ]
    ++ if not (validType fldty) then [] else
         [ Instance hdrGet [Fcn igetField [eEqn [eDummy] $ EVar getName] ] []
         , Instance hdrSet [Fcn isetField $ map conEqnSet cs] []
         ]

-- Given a (qualified) type name and a field name,
-- return the name of the selector function.
mkGetName :: Ident -> Ident -> Ident
mkGetName tycon fld = qualIdent (mkIdent getPrefix) $ qualIdent tycon fld

getPrefix :: String
getPrefix = "get$"

--------------------------------------------

derTypeable :: Deriver
derTypeable mctx 0 (i, _) _ _ = do
  -- The module name we need is the current module for regular deriving,
  -- and the module of the type for standalone deriving.
  -- We use mctx to decide which it is.
  mn <- getDefModuleName mctx
  return [mkTypeableInst mn i]
derTypeable _ _ lhs _ e = cannotDerive lhs e

-- Generate a Typeable instance given a module and type/class name.
mkTypeableInst :: IdentModule -> Ident -> EDef
mkTypeableInst mn i =
  let
    loc = getSLoc i
    itypeRep  = mkIdentSLoc loc "typeRep"
    i_mkTyCon = mkBuiltin loc "_mkTyCon"
    etyp = EVar (mkIdentSLoc loc nameDataTypeableTypeable)
    hdr = EApp etyp (EVar $ qualIdent mn i)
    mdl = ELit loc $ LStr $ unIdent mn
    nam = ELit loc $ LStr $ unIdent i
    eqns = eEqns [] $ eAppI2 i_mkTyCon mdl nam
    inst = Instance hdr [Fcn itypeRep eqns] []
  in inst

--------------------------------------------

getFieldTys :: Either [SType] [ConstrField] -> [EType]
getFieldTys (Left ts) = map snd ts
getFieldTys (Right ts) = map (snd . snd) ts

conFieldTys :: Constr -> [EType]
conFieldTys (Constr _ _ _ _ as) = getFieldTys as

-- If there is no mctx we use the default strategy to derive the instance context.
-- The default strategy basically is to require the class constraint for every
-- constructor argument (except direct recursion) with free type variables.
-- E.g.  data T a = C a | D (a, Int) deriving Eq
-- will get context  (Eq a, Eq (a, Int))
-- Used for regular deriving, not standalone.
mkHdr :: StandM -> LHS -> [Constr] -> EConstraint -> T EConstraint
mkHdr mctx lhs cs cls = mkHdrWithTyVarConstraint mctx lhs cs cls Nothing

mkHdrWithTyVarConstraint :: StandM -> LHS -> [Constr] -> EConstraint -> Maybe EConstraint -> T EConstraint
mkHdrWithTyVarConstraint (Just (ctx, _)) _ _ _ _ = return ctx
mkHdrWithTyVarConstraint _ lhs@(_, iks) cs cls tyVarConstraint = do
  ty <- mkLhsTy 0 lhs
  let ctys :: [EType]  -- All top level types used by the constructors.
      ctys = nubBy eqEType [ tt
                           | Constr evs _ _ _ flds <- cs
                           , tt <- getFieldTys flds
                           , not (ty `eqEType` tt)
                           , not $ null $ freeTyVars [tt] \\ map idKindIdent evs
                           ]
      tyVars = map (EVar . idKindIdent) iks  -- type variables in type definition
      iks' = map (`IdKind` EVar dummyIdent) (freeTyVars [cls])  -- free type variables in the derived class
      tyVarConstraints = maybe [] (\c -> map (tApp c) tyVars) tyVarConstraint
--  traceM $ "mkHdrWithTyVarConstraints: " ++ show (cls, iks')
  pure $ eForall (iks' ++ iks) $ addConstraints (map (tApp cls) ctys ++ tyVarConstraints) $ tApp cls ty

-- instance header for Functor, Foldable, Traversable
mkHdr1 :: StandM -> LHS -> [Constr] -> EConstraint -> T EConstraint
mkHdr1 (Just (ctx, _)) _ _ _ = return ctx
mkHdr1 _ lhs@(_, iks) cs cls = do
  ty' <- mkLhsTy 1 lhs
  let tvar = idKindIdent $ last iks               -- safe, because iks is non-null when calling mkHdr1
      ctys :: [EType]                             -- All top level types used by the constructors.
      ctys = nubBy eqEType [ tt
                           | Constr evs _ _ _ flds <- cs
                           , t <- getFieldTys flds
                           , tt <- mkCtx t
                           , not (tt `eqEType` ty')
                           , not $ null $ freeTyVars [tt] \\ map idKindIdent evs
                           ]
      mkCtx :: EType -> [EType]
      mkCtx t =
        case getExprTuple t of
          Just ts -> concatMap mkCtx ts
          Nothing ->
            case getAppM t of
              Just (con, ts@(_:_)) ->
                let tt = eApps (EVar con) (init ts) in
                case last ts of
                  EVar v | v == tvar -> [tt]
                         | otherwise -> []
                  _ ->
                    case mkCtx (last ts) of
                      [] -> []
                      tts -> tt : tts
              _ -> []
  pure $ eForall (init iks) $ addConstraints (map (tApp cls) ctys) $ tApp cls ty'

-- Used for regular deriving, not standalone.
mkLhsTy :: Int -> LHS -> T EType
mkLhsTy narg (t, iks) = do
  mn <- gets moduleName
  return $ tApps (qualIdent mn t) $ map tVarK $ dropEnd narg iks

mkPat :: Constr -> String -> (EPat, [Expr])
mkPat (Constr _ _ c _ flds) s =
  let n = either length length flds
      vs = mkVars (getSLoc c) n s
  in  (tApps c vs, vs)

mkVars :: SLoc -> Int -> String -> [Expr]
mkVars loc n s = map (EVar . mkIdentSLoc loc . (s ++) . show) [1..n]

cannotDerive :: LHS -> EConstraint -> T [EDef]
cannotDerive (c, _) e = tcError (getSLoc e) $ "Cannot derive " ++ showEType (EApp e (EVar c))

--------------------------------------------

derEq :: Deriver
derEq mctx 0 lhs cs eeq = do
  hdr <- mkHdr mctx lhs cs eeq
  let loc = getSLoc eeq
      mkEqn c =
        let (xp, xs) = mkPat c "x$"
            (yp, ys) = mkPat c "y$"
        in  eEqn [xp, yp] $ if null xs then eTrue else foldr1 eAnd $ zipWith eEq xs ys
      eqns = if null cs then [eEqn [eDummy, eDummy] eTrue] else map mkEqn cs ++ [eEqn [eDummy, eDummy] eFalse]
      iEq = mkIdentSLoc loc "=="
      eEq = eAppI2 (mkBuiltin loc "==")
      eAnd = eAppI2 (mkBuiltin loc "&&")
      eTrue = EVar $ mkBuiltin loc "True"
      eFalse = EVar $ mkBuiltin loc "False"
      inst = Instance hdr [Fcn iEq eqns] []
--  traceM $ showEDefs [inst]
  return [inst]
derEq _ _ lhs _ e = cannotDerive lhs e

--------------------------------------------

derOrd :: Deriver
derOrd mctx 0 lhs cs eord = do
  hdr <- mkHdr mctx lhs cs eord
  let loc = getSLoc eord
      mkEqn c =
        let (xp, xs) = mkPat c "x$"
            (yp, ys) = mkPat c "y$"
        in  [eEqn [xp, yp] $ if null xs then eEQ else foldr1 eComb $ zipWith eCompare xs ys
            ,eEqn [xp, eDummy] eLT
            ,eEqn [eDummy, yp] eGT]
      eqns = if null cs then [eEqn [eDummy, eDummy] eEQ] else concatMap mkEqn cs
      iCompare = mkIdentSLoc loc "compare"
      eCompare = eAppI2 (mkBuiltin loc "compare")
      eComb = eAppI2 (mkBuiltin loc "<>")
      eEQ = EVar $ mkBuiltin loc "EQ"
      eLT = EVar $ mkBuiltin loc "LT"
      eGT = EVar $ mkBuiltin loc "GT"
      inst = Instance hdr [Fcn iCompare eqns] []
--  traceM $ showEDefs [inst]
  return [inst]
derOrd _ _ lhs _ e = cannotDerive lhs e

--------------------------------------------

derBounded :: Deriver
derBounded mctx 0 lhs cs@(c0:_) ebnd = do
  hdr <- mkHdr mctx lhs cs ebnd
  let loc = getSLoc ebnd
      mkEqn bnd (Constr _ _ c _ flds) =
        let n = either length length flds
        in  eEqn [] $ tApps c (replicate n bnd)

      iMinBound = mkIdentSLoc loc "minBound"
      iMaxBound = mkIdentSLoc loc "maxBound"
      eMinBound = EVar (mkBuiltin loc "minBound")
      eMaxBound = EVar (mkBuiltin loc "maxBound")
      minEqn = mkEqn eMinBound c0
      maxEqn = mkEqn eMaxBound (last cs)
      inst = Instance hdr [Fcn iMinBound [minEqn], Fcn iMaxBound [maxEqn]] []
  -- traceM $ showEDefs [inst]
  return [inst]
derBounded _ _ lhs _ e = cannotDerive lhs e

--------------------------------------------

derEnum :: Deriver
derEnum mctx 0 lhs cs@(c0:_) enm | all isNullary cs = do
  hdr <- mkHdr mctx lhs cs enm
  let loc = getSLoc enm

      eFirstCon = case c0 of Constr _ _ c _ _ -> tCon c
      eLastCon = case last cs of Constr _ _ c _ _ -> tCon c

      iFromEnum = mkIdentSLoc loc "fromEnum"
      eFromEnum = eAppI (mkBuiltin loc "fromEnum")
      iToEnum = mkIdentSLoc loc "toEnum"
      iEnumFrom = mkIdentSLoc loc "enumFrom"
      iEnumFromThen = mkIdentSLoc loc "enumFromThen"
      eEnumFromTo = eAppI2 (mkBuiltin loc "enumFromTo")
      eEnumFromThenTo = eAppI3 (mkBuiltin loc "enumFromThenTo")
      enumFromEqn =
        -- enumFrom x = enumFromTo x (last cs)
        let x = EVar (mkIdentSLoc loc "x")
        in eEqn [x] (eEnumFromTo x eLastCon)
      enumFromThenEqn =
        -- enumFromThen x1 x2 = if fromEnum x2 >= fromEnum x1 then enumFromThenTo x1 x2 (last cs) else enumFromThenTo x1 x2 (head cs)
        let
          x1 = EVar (mkIdentSLoc loc "x1")
          x2 = EVar (mkIdentSLoc loc "x2")
        in eEqn [x1, x2] (EIf (eAppI2 (mkBuiltin loc ">=") (eFromEnum x2) (eFromEnum x1)) (eEnumFromThenTo x1 x2 eLastCon) (eEnumFromThenTo x1 x2 eFirstCon))
      inst = Instance hdr [Fcn iFromEnum (fromEnumEqns loc cs), Fcn iToEnum (toEnumEqns loc cs), Fcn iEnumFrom [enumFromEqn], Fcn iEnumFromThen [enumFromThenEqn]] []
  return [inst]
derEnum _ _ lhs _ e = cannotDerive lhs e

isNullary :: Constr -> Bool
isNullary (Constr _ _ _ _ flds) = either null null flds

fromEnumEqns :: SLoc -> [Constr] -> [Eqn]
fromEnumEqns loc cs = zipWith mkFrom cs [0..]
  where
    mkFrom (Constr _ _ c _ _) i = eEqn [EVar c] $ ELit loc (LInt i)

toEnumEqns :: SLoc -> [Constr] -> [Eqn]
toEnumEqns loc cs = zipWith mkTo cs [0..] ++ [eEqn [eDummy] $ eAppI (mkBuiltin loc "error") (ELit loc (LStr "toEnum: out of range"))]
  where
    mkTo (Constr _ _ c _ _) i = eEqn [ELit loc (LInt i)] $ EVar c

--------------------------------------------

derIx :: Deriver
derIx mctx 0 lhs cs@(c0:cs') eix = do
  hdr <- mkHdr mctx lhs cs eix
  let loc = getSLoc eix
      iRange       = mkIdentSLoc loc "range"
      iUnsafeIndex = mkIdentSLoc loc "unsafeIndex"
      iInRange     = mkIdentSLoc loc "inRange"
  if all isNullary cs then do
    let iToInt = mkIdentSLoc loc "toInt"
        iFromInt = mkIdentSLoc loc "fromInt"
        eToInt = eAppI iToInt
        eFromInt = eAppI iFromInt
        eEnumFromTo = eAppI2 (mkBuiltin loc "enumFromTo")
        eSub = eAppI2 (mkBuiltin loc "-")
        eAnd = eAppI2 (mkBuiltin loc "&&")
        eLE = eAppI2 (mkBuiltin loc "<=")
        x = EVar (mkIdentSLoc loc "x")
        y = EVar (mkIdentSLoc loc "y")
        z = EVar (mkIdentSLoc loc "z")
        w = EVar (mkIdentSLoc loc "w")
        rangeEqn = eEqn [ETuple [x, y]] $ EListish (LCompr (eFromInt z) [SBind z (eEnumFromTo (eToInt x) (eToInt y))])
        unsafeIndexEqn = eEqn [ETuple [x, eDummy], y] $ eSub (eToInt y) (eToInt x)
        inRangeEqn = eEqn [ETuple [x, y], z] $ ECase (eToInt z) [(w, oneAlt $ eAnd (eLE (eToInt x) w) (eLE w (eToInt y)))]
        inst = Instance hdr [Fcn iRange [rangeEqn], Fcn iUnsafeIndex [unsafeIndexEqn], Fcn iInRange [inRangeEqn]] [Fcn iToInt (fromEnumEqns loc cs), Fcn iFromInt (toEnumEqns loc cs)]
    return [inst]
  else if null cs' then do
    let Constr _ _ iC0 _ _ = c0
        eAnd = eAppI2 (mkBuiltin loc "&&")
        eAdd = eAppI2 (mkBuiltin loc "+")
        eMul = eAppI2 (mkBuiltin loc "*")
        eRange           = eAppI  (mkBuiltin loc "range")
        eUnsafeIndex     = eAppI2 (mkBuiltin loc "unsafeIndex")
        eInRange         = eAppI2 (mkBuiltin loc "inRange")
        eUnsafeRangeSize = eAppI  (mkBuiltin loc "unsafeRangeSize")
        (xp, xs) = mkPat c0 "x$"
        (yp, ys) = mkPat c0 "y$"
        (zp, zs) = mkPat c0 "z$"
        rangeEqn = eEqn [ETuple [xp, yp]] $ EListish (LCompr (tApps iC0 zs) (zipWith3 (\x y z -> SBind z (eRange (ETuple [x, y]))) xs ys zs))
        unsafeIndexEqn =
          let mkUnsafeIndex x y z = eUnsafeIndex (ETuple [x, y]) z
              mkUnsafeRangeSize x y = eUnsafeRangeSize (ETuple [x, y])
          in eEqn [ETuple [xp, yp], zp] $ foldl (\ acc (x, y, z) -> eAdd (mkUnsafeIndex x y z) (eMul (mkUnsafeRangeSize x y) acc)) (mkUnsafeIndex (head xs) (head ys) (head zs)) $ zip3 (tail xs) (tail ys) (tail zs)
        inRangeEqn = eEqn [ETuple [xp, yp], zp] $ foldr1 eAnd $ zipWith3 (\x y z -> eInRange (ETuple [x, y]) z) xs ys zs
        inst = Instance hdr [Fcn iRange [rangeEqn], Fcn iUnsafeIndex [unsafeIndexEqn], Fcn iInRange [inRangeEqn]] []
    return [inst]
  else
    cannotDerive lhs eix
derIx _ _ lhs _ e = cannotDerive lhs e

--------------------------------------------

derShow :: Deriver
derShow mctx 0 lhs cs eshow = do
  hdr <- mkHdr mctx lhs cs eshow
  fixLookup <- getFixLookup mctx  -- fixity lookup function.  Not used yet.
  let loc = getSLoc eshow
      mkEqn c@(Constr _ _ name isInfix fields) =
        let (xp, xs) = mkPat c "x$"
        in  eEqn [varp, xp] $ showRHS name isInfix xs fields

      var = EVar . mkBuiltin loc
      varp = EVar $ mkIdentSLoc loc "p"
      lit = ELit loc

      iShowsPrec = mkIdentSLoc loc "showsPrec"
      eShowsPrec n = eApp2 (var "showsPrec") (lit (LInt n))
      eShowString s = EApp (var "showString") (lit (LStr s))
      eParen n = eApp2 (var "showParen") (eApp2 (var ">") varp (lit (LInt n)))
      eShowL s = foldr1 ejoin . intersperse (eShowString s)
      ejoin = eApp2 (var ".")

      showRHS nm _ [] _ = eShowString (unIdentPar nm)
      showRHS nm inf xs (Left   _) = showRHSN nm inf xs
      showRHS nm _ xs (Right fs) = showRHSR nm $ zip (map fst fs) xs

      showRHSN nm inf xs =
        if inf then
          let p = snd $ fixLookup nm
          in eParen p $ eShowL " " [eShowsPrec (p + 1) (xs !! 0), eShowString (unIdentTick nm), eShowsPrec (p + 1) (xs !! 1)]
        else
          eParen 10 $ eShowL " " $ eShowString (unIdentPar nm) : map (eShowsPrec 11) xs

      showRHSR nm fxs =
        eShowString (unIdentPar nm ++ " {") `ejoin`
        eShowL ", " (map fld fxs) `ejoin`
        eShowString "}"
          where fld (f, x) = eShowString (unIdentPar f ++ " = ") `ejoin` eShowsPrec 0 x

      eqns = map mkEqn cs
      inst = Instance hdr [Fcn iShowsPrec eqns] []
--  traceM $ showEDefs [inst]
  return [inst]
derShow _ _ lhs _ e = cannotDerive lhs e

unIdentPar :: Ident -> String
unIdentPar i =
  let s = unIdent i
  in  if isAlpha (head s) then s else "(" ++ s ++ ")"

unIdentTick :: Ident -> String
unIdentTick i =
  let s = unIdent i
  in  if isAlpha (head s) then "`" ++ s ++ "`" else s

--------------------------------------------

derRead :: Deriver
derRead mctx 0 lhs cs eread = do
  hdr <- mkHdr mctx lhs cs eread
  fixLookup <- getFixLookup mctx -- fixity lookup function
  let
    loc = getSLoc eread
    iReadPrec = mkIdentSLoc loc "readPrec"
    eReadPrec = EVar (mkBuiltin loc "readPrec")
    iReadList = mkIdentSLoc loc "readList"
    iReadListPrec = mkIdentSLoc loc "readListPrec"
    eReadListDefault = EVar (mkBuiltin loc "readListDefault")
    eReadListPrecDefault = EVar (mkBuiltin loc "readListPrecDefault")
    eParens = eAppI (mkBuiltin loc "parens")
    eChoice = eAppI2 (mkBuiltin loc "+++")
    ePrec n = eAppI2 (mkBuiltin loc "prec") (ELit loc (LInt n))
    iExpectP = mkBuiltin loc "expectP"
    eExpectIdent s = eAppI iExpectP (eAppI (mkBuiltin loc "Ident") (ELit loc (LStr s)))
    eExpectPunc s = eAppI iExpectP (eAppI (mkBuiltin loc "Punc") (ELit loc (LStr s)))
    eExpectSymbol s = eAppI iExpectP (eAppI (mkBuiltin loc "Symbol") (ELit loc (LStr s)))
    eReadField = eAppI (mkBuiltin loc "step") eReadPrec
    eReadNamedField name = eAppI2 (mkBuiltin loc "readField") (ELit loc (LStr name)) (eAppI (mkBuiltin loc "reset") eReadPrec)
    eReturn = eAppI (mkBuiltin loc "return")
    ePfail = EVar (mkBuiltin loc "pfail")
    readConstr c@(Constr _ _ ident isInfix fields) =
      let (xe, xs) = mkPat c "x$"
          name = unIdent ident
          readName = map SThen $ if isAlpha (head name) then [eExpectIdent name] else [eExpectPunc "(", eExpectSymbol name, eExpectPunc ")"]
          readNameInfix = map SThen $ if isAlpha (head name) then [eExpectPunc "`", eExpectIdent name, eExpectPunc "`"] else [eExpectSymbol name]
      in case fields of
        Left _ ->
          if isInfix then
            ePrec (snd $ fixLookup ident) $ EDo Nothing $ [SBind (xs !! 0) eReadField] ++ readNameInfix ++ [SBind (xs !! 1) eReadField, SThen (eReturn xe)]
          else
            ePrec 10 $ EDo Nothing $ readName ++ map (\x -> SBind x eReadField) xs ++ [SThen $ eReturn xe]
        Right fs -> ePrec 11 $ EDo Nothing $ readName ++ [SThen $ eExpectPunc "{"] ++ intersperse (SThen $ eExpectPunc ",") (zipWith (\(f, _) x -> SBind x (eReadNamedField (unIdentPar f))) fs xs) ++ [SThen $ eExpectPunc "}", SThen $ eReturn xe]
    readPrecEqn = eEqn [] $ if null cs then ePfail else eParens $ foldr1 eChoice (map readConstr cs)
    readListEqn = eEqn [] eReadListDefault
    readListPrecEqn = eEqn [] eReadListPrecDefault
    inst = Instance hdr [Fcn iReadPrec [readPrecEqn], Fcn iReadList [readListEqn], Fcn iReadListPrec [readListPrecEqn]] []
  return [inst]
derRead _ _ lhs _ e = cannotDerive lhs e

--------------------------------------------

-- Deriving for the Data class.
--  data T a = A
derData :: Deriver
derData mctx _ lhs@(utyname, vks) cs edata = do
  let
    loc = getSLoc edata
    mkB = mkBuiltin loc
    mkI = mkIdentSLoc loc
    lit = ELit loc
    str = lit . LStr . unIdentPar
    eList = EListish . LList
    etyp = EVar (mkI nameDataTypeableTypeable)
  hdr <- mkHdrWithTyVarConstraint mctx lhs cs edata (Just etyp)
  mn <- getDefModuleName mctx
  let
    tyname = qualIdent mn utyname
    iMkDataType = mkB "mkDataType"
    iMkConstrTag = mkB "mkConstrTag"
    iConstrIndex = mkB "constrIndex"
    iPrefix = mkB "Prefix"
    iInfix = mkB "Infix"
    eK = EVar $ mkI "k$"
    eZ = EVar $ mkI "z$"
    eC = EVar $ mkI "c$"
    gfoldlDef = Fcn (mkI "gfoldl") $ map con cs
      where con c@(Constr _ _ name _ _) = eEqn [eK, eZ, p] $ foldl (eApp2 eK) (EApp eZ (EVar name)) xs
                                          where (p, xs) = mkPat c "x$"
    gunfoldDef = Fcn (mkI "gunfold") [eEqn [eK, eZ, eC] $ ECase (eAppI iConstrIndex eC) $ zipWith con [1..] cs]
      where con k (Constr _ _ name _ eflds) = (lit $ LInt k, oneAlt $ foldr EApp (EApp eZ (EVar name)) (replicate n eK))
                                              where n = either length length eflds
    toConstrDef = Fcn (mkI "toConstr") $ zipWith con cs eConDefs
      where con c e = eEqn [fst $ mkPat c "x$"] e
    dataTypeOfDef = Fcn (mkI "dataTypeOf") [eEqn [eDummy] $ EVar iTyDef]
    dataCastDef = case length vks of
                    1 -> mk "1"
                    2 -> mk "2"
                    _ -> []
                    where mk s = [Fcn (mkI $ "dataCast" ++ s) [eEqn [] $ EVar $ mkB $ "gcast" ++ s]]
    iTyDef = mkI "ty$"
    tyDef = Fcn iTyDef [ eEqn [] $ eAppI2 iMkDataType (str tyname) (eList eConDefs) ]
    iConDefs = [ mkI $ "con$" ++ show i | i <- [1 .. length cs] ]
    eConDefs = map EVar iConDefs
    constrInfo k (Constr _ _ name infx eflds) =
      eApps (EVar iMkConstrTag) [ EVar iTyDef,
                                  str name,
                                  lit $ LInt k,
                                  eList $ map str flds,
                                  EVar $ if infx then iInfix else iPrefix
                                ]
        where flds = case eflds of Left _ -> []; Right xs -> map fst xs

    mdefs = (if null cs then [] else [gfoldlDef, gunfoldDef, toConstrDef]) ++
            dataCastDef ++ [dataTypeOfDef]
    edefs = tyDef : zipWith3 (\ k i c -> Fcn i [eEqn [] $ constrInfo k c]) [1..] iConDefs cs
    inst = Instance hdr mdefs edefs
--  traceM (show inst)
  return [inst]

--------------------------------------------

derFunctor :: Deriver
derFunctor mctx 1 lhs@(_, tyvs@(_:_)) cs efunctor = do
  hdr <- mkHdr1 mctx lhs cs efunctor
  let loc = getSLoc efunctor
      var = idKindIdent (last tyvs)
      eqns = map mkEqn cs
      mkEqn c@(Constr _ _ con _ flds) =
        let (xp, xs) = mkPat c "x$"
            ts = getFieldTys flds
            rhs = eApps (EVar con) $ zipWith EApp (map (mkFmap eF) ts) xs
        in  eEqn [EVar iF, xp] rhs

      mkFmap :: Expr -> EType -> Expr    -- result has type a->a
      mkFmap f t =
        case getExprTuple t of
          Just ts ->
            let fs = map (mkFmap eF) ts
                ft = mkBuiltin loc ("fmapTuple" ++ show (length ts))
            in  eApps (EVar ft) fs
          Nothing ->
            case getAppM t of
              Just (con, []) | con == var -> f
              Just (_, ts@(_:_)) -> eFmap (mkFmap f (last ts))
              _ -> eId

      iF = mkIdentSLoc loc "f"
      eF = EVar iF
      eId = EVar (mkBuiltin loc "id")
      iFmap = mkIdentSLoc loc "fmap"
      eFmap = eAppI (mkBuiltin loc "fmap")
      inst = Instance hdr [Fcn iFmap eqns] []
  --traceM $ showEDefs [inst]
  return [inst]
derFunctor _ _ lhs _ e = cannotDerive lhs e

--------------------------------------------

derFoldable :: Deriver
derFoldable mctx 1 lhs@(_, tyvs@(_:_)) cs efoldable = do
  hdr <- mkHdr1 mctx lhs cs efoldable
  let loc = getSLoc efoldable
      var = idKindIdent (last tyvs)
      eqns = map mkEqn cs
      mkEqn c =
        let (xp, xs) = mkPat c "x$"
            ts = conFieldTys c
            rhs = foldr EApp eZ (zipWith EApp (map (mkFold eF) ts) xs)
        in  eEqn [EVar iF, EVar iZ, xp] rhs

      mkFold :: Expr -> EType -> Expr   -- result has type a->b->b
      mkFold f t =
        case getExprTuple t of
          Just ts ->
            let fs = map (mkFold eF) ts
                ft = mkBuiltin loc ("foldTuple" ++ show (length ts))
            in  eApps (EVar ft) fs
          Nothing ->
            case getAppM t of
              Just (con, []) | con == var -> f
              Just (_, ts@(_:_)) -> eFfoldr (mkFold f (last ts))
              _ -> eFlipConst

      iF = mkIdentSLoc loc "f"
      eF = EVar iF
      iZ = mkIdentSLoc loc "z"
      eZ = EVar iZ
      iFoldr = mkIdentSLoc loc "foldr"
      eFfoldr = eAppI (mkBuiltin loc "ffoldr")
      eFlipConst = EVar (mkBuiltin loc "flipConst")
      inst = Instance hdr [Fcn iFoldr eqns] []
  --traceM $ showEDefs [inst]
  return [inst]
derFoldable _ _ lhs _ e = cannotDerive lhs e


--------------------------------------------

derTraversable :: Deriver
derTraversable mctx 1 lhs@(_, tyvs@(_:_)) cs eTraversable = do
  hdr <- mkHdr1 mctx lhs cs eTraversable
  let loc = getSLoc eTraversable
      var = idKindIdent (last tyvs)
      eqns = map mkEqn cs
      mkEqn c@(Constr _ _ con _ flds) =
        let (xp, xs) = mkPat c "x$"
            ts = getFieldTys flds
            rhs = foldl eAp (EApp ePure (EVar con)) $ zipWith EApp (map (mkTrav eF) ts) xs
        in  eEqn [EVar iF, xp] rhs

      mkTrav :: Expr -> EType -> Expr    -- result has type a->f b
      mkTrav f t =
        case getExprTuple t of
          Just ts ->
            let fs = map (mkTrav eF) ts
                ft = mkBuiltin loc ("travTuple" ++ show (length ts))
            in  eApps (EVar ft) fs
          Nothing ->
            case getAppM t of
              Just (con, []) | con == var -> f
              Just (_, ts@(_:_)) -> eTrav (mkTrav f (last ts))
              _ -> ePure

      iF = mkIdentSLoc loc "f"
      eF = EVar iF
      ePure = EVar (mkBuiltin loc "pure")
      eAp = eAppI2 (mkBuiltin loc "<*>")
      iTrav = mkIdentSLoc loc "traverse"
      eTrav = eAppI (mkBuiltin loc "traverse")
      inst = Instance hdr [Fcn iTrav eqns] []
  --traceM $ showEDefs [inst]
  return [inst]
derTraversable _ _ lhs _ e = cannotDerive lhs e

--------------------------------------------

-- If we have C :: Type -> Constraint and
--  newtype N = MkN T deriving C via V
-- we will derive
--  instance C N where
--    ... coerce @N @V ...   -- covariant use of N, flip for contravariant
-- assuming we already have
--  instance C V
-- this will be type correct.
-- In case there is no 'via V' we use V=T.
--
-- For a constructor class, CC :: (Type->Type) -> Constraint
--  newtype CN a - MkCN (CT a) deriving CC via CV
-- we will derive
--  instance CC CN where
--    ... coerce @CN @CV ...   -- covariant use of CN, flip for contravariant
-- assuming we already have
--  instance CC CV
-- this will be type correct.
-- In case there is no 'via V' we use CV=CT.
-- Note the use of CT, not (CT a).  So the type wrapped by MkCN needs to be eta reduced.

getViaM :: Int -> LHS -> Constr -> Maybe EType
getViaM narg (_, iks) con =
  let oldty = conFieldTys con !! 0                -- the underlying type, full
  in  case etaReduce (takeEnd narg iks) oldty of  -- the underlying type, eta reduced
        ([], rt) -> Just rt
        _ -> Nothing

getVia :: Int -> LHS -> Constr -> T EType
getVia narg lhs con = maybe (tcError (getSLoc lhs) "Bad newtype deriving") return $ getViaM narg lhs con

-- Synonyms are expanded after kind checking.
-- There should be no synonyms in any of the symbol tables (except synTable).
expandSyn :: HasCallStack =>
             EType -> T EType
--expandSyn at | trace ("expandSyn: " ++ show at) False = undefined
expandSyn at = do
  syns <- gets synTable
  let
    rt = expandSyn' syns at
    -- Check that there are no unexpanded synonyms left
    chk (EApp f a) = do chk f; chk a
    chk (EVar i) =
      case M.lookup i syns of
        Nothing -> return ()
        _ -> tcError (getSLoc i) $ "bad synonym use: " ++ showIdent i ++ " in " ++ showEType at
    chk (EUVar _) = return ()
    chk (EForall _ _ t) = chk t
    chk (ELit _ _) = return ()
    chk _ = impossible
  chk rt
  return rt

expandSyn' :: HasCallStack =>
              SynTable -> EType -> EType
expandSyn' syns = esyn
  where
    esyn = syn []
    -- Expand synonyms that have enough arguments
    syn ts t =
      case t of
        EApp f a -> syn (esyn a : ts) f
        EVar i ->
          case M.lookup i syns of
            Nothing -> eApps t ts
            Just (EForall _ vks tt) ->
              let is = map idKindIdent vks
                  s = zip is ts
                  lis = length is
                  lts = length ts
              in  if lis > lts then
                    eApps t ts
                  else
                    -- Too few arguments, just leave it alone
                    syn (drop lis ts) (subst s tt)
            Just _ -> impossible
        EUVar _ -> eApps t ts
        ESign a _ -> syn ts a   -- Throw away signatures, they don't affect unification
        EForall b iks tt | null ts -> EForall b iks (esyn tt)
        ELit _ (LStr _) -> t
        ELit _ (LInteger _) -> t
        _ -> impossiblePP t


-- Convert a Set of Classes to a list while expanding synonyms.
expandTup :: EType -> T [EType]
expandTup t = flattenTup <$> expandSyn t

-- Pure variant of expandTup: expand synonyms with the given synonym table.
-- For use outside the T monad (which is needed to report errors).
expandTup' :: SynTable -> EType -> [EType]
expandTup' syns = flattenTup . expandSyn' syns

-- Flatten nested constraint tuples into single-class constraints.
-- Synonyms must already have been expanded.
flattenTup :: EType -> [EType]
flattenTup t =
  case getExprTuple t of
    Just xs -> concatMap flattenTup xs
    Nothing -> [t]

-- The class names of the given constraints: [C a, D b] ~> [C, D]
classSetNames :: [EType] -> [Ident]
classSetNames cs = [ qi | c <- cs, (qi, _) <- maybeToList (getAppM c) ]

-- Replace the innermost constraint of 'forall vs. ctx => cc' with 'nc'.
replaceHead :: EConstraint -> EConstraint -> EConstraint
replaceHead nc = go
  where go (EForall b iks t) = EForall b iks (go t)
        go t | Just (ctx, t') <- getImplies t = tImplies ctx (go t')
             | otherwise = nc

-- Get the last type argument of the last class constraint of 'cc',
-- i.e., the data type that is being derived.
newtypeArg :: EConstraint -> EType
newtypeArg cc =
  case getAppM cc of
    Just (c, ts@(_:_)) ->
      case getTupleConstr c of
        Just _ -> newtypeArg (last ts)
        _ -> last ts
    _ -> cc


newtypeDerVia :: StandM -> Int -> LHS -> Constr -> EConstraint -> EType -> T [EDef]
newtypeDerVia mctx narg lhs@(_, iks) con acls viaty = newtypeDer mctx narg lhs con acls v
  where v | Just (h, _) <- mctx, Just (_, args) <- getAppM (newtypeArg (dropForallContext h))
            = subst (zip (map idKindIdent (dropEnd narg iks)) args) viaty
          | otherwise = viaty

identCoerce :: Ident
identCoerce = mkBuiltin noSLoc "coerce"

newtypeDer :: StandM -> Int -> LHS -> Constr -> EConstraint -> EType -> T [EDef]
newtypeDer mctx narg lhs@(_tycon, iks) _con acls viaty = do
  let loc = getSLoc scls
      (clsIks, scls) = unForall acls
--  traceM ("newtypeDer: " ++ show (scls, viaty))
  ct <- gets classTable
  chms <-
    case mctx of
      Just (h, _) -> do
        clss <- expandTup (dropForallContext h)
        forM clss $ \cls -> do
          let qiCls = getAppCon cls
              clsQual = qualOf qiCls
          (ClassInfo _tyvar _supers _clsCon mits _fundep) <-
            case M.lookup qiCls ct of
            Nothing -> tcError loc $ "not a class " ++ showIdent qiCls
            Just x -> return x
          pure (clsQual, replaceHead cls h, mits)

      Nothing -> do
        newtyr <- mkLhsTy narg lhs                    -- the newtype, eta reduced
        let
          scdef = tApp scls newtyr       -- the instance we are trying to make
          ctxOld = tApp scls viaty
          ctx = filter (not . null . freeTyVars . (:[])) [ctxOld]
          iks' = dropEnd narg iks
        cdefs <- expandTup scdef
        forM cdefs $ \cdef -> do
          let qiCls = getAppCon cdef
              clsQual = qualOf qiCls
          (ClassInfo _tyvar supers clsCon mits _fundep) <-
            case M.lookup qiCls ct of
              Nothing -> tcError loc $ "not a class " ++ showIdent qiCls
              Just x -> return x
          let
            -- clsCon is the class constructor type
            --   forall ... t1 -> t2 -> C v1 ... vn
            -- extract v1...vn from this
            supVs = map unEVar $ snd $ getApp $ snd $ getArrows $ dropForallContext clsCon
              where unEVar (EVar i) = i; unEVar _ = impossible
            curTs = snd $ getApp cdef   -- extract the actual types in the instance
            xctx = filter hasTyVars $ map (subst s) supers     -- add the superclasses as extra context (if they have tyvars)
              where s = zip supVs curTs                        -- substitution to get the supers to use the right types
                    hasTyVars t = not $ null $ freeTyVars [t]
--          traceM $ "newtypeDer newtyr=" ++ show newtyr ++ ", acls=" ++ show acls ++ ", clsIks=" ++ show clsIks ++
--                   ", supers=" ++ show supers ++ ", (iks, iks')=" ++ show (iks, iks') ++
--                   ", clsCon=" ++ show clsCon ++ ", xctx=" ++ show xctx
--          traceM $ "newtypeDer " ++ show (xctx, ctx)
          pure (clsQual, eForall (clsIks ++ iks') $ addConstraints (xctx ++ ctx) cdef, mits)
  forM chms $ \(clsQual, hdr, mits) -> do
    -- hdr looks like forall vs . ctx => C t1 ... tn
    let (_, newtys) = getApp $ dropForallContext hdr
        mkMethod (mi, amty) = do
          let (tvs, mty) =
                case amty of
                  EForall _ xs (EApp (EApp _implies _Ca) t) -> (map idKindIdent xs, t)
                  _ -> impossiblePP amty
              qvar t = EQVar t kType
              nty = subst (zip tvs newtys) mty
              -- Any leading quantifier in nty (used in the method signature)
              -- also scopes over vty (used in the method body).
              -- The substitution above might have changed the bound variables.
              -- Redo the alpha conversion for vty before substituting in the viaty.
              vty  = subst (zip tvs (init newtys ++ [viaty])) $ dropForallContext $
                    case (mty, nty) of
                      (EForall _ iks' t, EForall _ iks'' _) -> subst alpha t
                        where alpha = zipWith (\ (IdKind i' _) (IdKind i'' _) -> (i', EVar i'')) iks' iks''
                      _ -> mty
              msign = Sign [mi] (qvar nty)
              qmi = EQVar (EVar $ qualIdent clsQual mi) amty   -- Use a qualified name for the method
              body = Fcn mi [eEqn [] $ eAppI2 (setSLocIdent loc identCoerce) (ETypeArg $ qvar vty) qmi]
--        traceM $ "mkMethod: mi=" ++ show mi ++ "\n  mty=" ++ show mty ++ "\n  tvs=" ++ show tvs ++ "\n  newtys=" ++ show newtys ++ "\n  viaty=" ++ show viaty ++ "\n  nty=" ++ show nty ++ "\n  vty=" ++ show vty
          unless (length tvs == length newtys) $
            mhsError "mkMethod: arity"
          return [msign, body]
--  traceM $ "newtypeDer " ++ show (hdr) -- , newtys, xiks, supers, hdr)
    body <- concat <$> mapM mkMethod mits

--  traceM $ "newtypeDer: " ++ show (Instance hdr body [])
    return (Instance hdr body [])

-- Eta reduce as many of the variables as possible.
-- E.g. etaReduce [a,b] (T a b) = ([], T)
--      etaReduce [a,b] (T Int b) = ([a], T Int)
etaReduce :: [IdKind] -> EType -> ([IdKind], EType)
etaReduce ais = eta (reverse ais)
  where eta (IdKind i _ : is) (EApp t (EVar i')) | i == i' && i `notElem` freeTyVars [t] = eta is t
        eta is t = (reverse is, t)

anyclassDer :: StandM -> Int -> LHS -> EConstraint -> T [EDef]
anyclassDer mctx _ lhs cls = do
  hdr <- mkHdr mctx lhs [] cls
  return [Instance hdr [] []]

--------------------------------------------

derGeneric :: Deriver
derGeneric mctx 0 lhs cs egeneric = do
  hdr <- mkHdr mctx lhs cs egeneric
  let
    inst = Instance hdr [] []
  return [inst]
derGeneric _ _ lhs _ e = cannotDerive lhs e

derGeneric1 :: Deriver
derGeneric1 mctx 1 lhs cs egeneric1 = do
  hdr <- mkHdr1 mctx lhs cs egeneric1
  let
    inst = Instance hdr [] []
  return [inst]
derGeneric1 _ _ lhs _ e = cannotDerive lhs e
