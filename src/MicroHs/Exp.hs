{-# OPTIONS_GHC -Wno-unused-imports #-}
-- Copyright 2023 Lennart Augustsson
-- See LICENSE file for full license.
module MicroHs.Exp(
  Exp(..),
  substExp, substExpMany,
  app2, app3,
  allVarsExp, freeVars,
  lams, apps,
  mkForExp, getForExp, IsJavascript,
  litPrim,
  ) where
import qualified Prelude(); import MHSPrelude
import Data.Char
import Data.List
import Data.Maybe(fromMaybe, isJust, isNothing)
import MicroHs.Ident
import qualified MicroHs.IdentMap as M
import MicroHs.Expr(Lit(..), PrimOp(..), showLit, CType(..), lPrim)
import MicroHs.List
import Mhs.Text.PrettyPrint.HughesPJLiteClass
import Debug.Trace

data Exp
  = Var Ident
  | App Exp Exp
  | Lam Ident Exp
  | Lit Lit
  deriving (Eq, Show)

instance NFData Exp where
  rnf (Var a) = rnf a
  rnf (App a b) = rnf a `seq` rnf b
  rnf (Lam a b) = rnf a `seq` rnf b
  rnf (Lit a) = rnf a

-- A primitive that has no constructor of its own.
litPrim :: String -> Exp
litPrim = Lit . lPrim

app2 :: Exp -> Exp -> Exp -> Exp
app2 f a1 a2 = App (App f a1) a2

app3 :: Exp -> Exp -> Exp -> Exp -> Exp
app3 f a1 a2 a3 = App (app2 f a1 a2) a3

--instance Show Exp where
--  show = render . ppExp

instance Pretty Exp where
  pPrintPrec _ _ = ppExp

ppExp :: Exp -> Doc
ppExp (App (Lam i b) e) =
  parens $ sep [text "let" <+> ppIdent i <+> text "=" <+> ppExp e, text "in" <+> ppExp b]
ppExp ae =
  case ae of
    Var i -> ppIdent i
    App f a -> parens $ ppExp f <+> ppExp a
    Lam i e -> parens $ text "\\" <> ppIdent i <> text "." <+> ppExp e
    Lit l -> text (showLit l)

-- Index of an identifier of the form a<n>; -1 for any other name.
-- The name a@(1 + maximum (map aIndex vs)) is therefore distinct
-- from every name in vs: names a<n> in vs have n <= the maximum,
-- and every other name differs from the a<n> form.  This replaces
-- the former linear search over a0, a1, ... with repeated
-- membership scans, which made capture-avoiding substitution
-- cubic on terms with many a<n> variables (upstream 01ebc904).
aIndex :: Ident -> Int
aIndex v =
  case unIdent v of
    'a' : ds@(_:_) | all isDigit ds -> foldl (\ k c -> 10 * k + ord c - ord '0') 0 ds
    _ -> -1 :: Int

substExp :: Ident -> Exp -> Exp -> Exp
substExp si se ae =
  go ae
  where
    -- Computed once and shared by the whole traversal, instead of
    -- recomputing freeVars se and allVarsExp se at every binder.
    fvse = freeVars se
    seIdx = maximum (-1 : map aIndex (si : allVarsExp se))
    go e =
      case e of
        Var i -> if i == si then se else e
        App f a -> App (go f) (go a)
        Lam i b -> if si == i then
                     e
                   else if i `elem` fvse then
                     let j = mkIdent ("a" ++ show (1 + maximum (seIdx : map aIndex (allVarsExp b))))
                     in
                       --trace ("substExp " ++ show [si, i, j]) $
                       Lam j (go (substExp i (Var j) b))
                   else
                       Lam i (go b)
        Lit _ -> e

-- Capture-avoiding simultaneous substitution of many variables.
-- Traverses the expression once instead of once per variable.
substExpMany :: M.Map Exp -> Exp -> Exp
substExpMany mp ae
  | M.null mp = ae
  | otherwise = go mp ae
  where
    rngVars = M.fromList [ (v, ()) | e <- M.elems mp, v <- freeVars e ]
    -- Maximum a<n> indices over the substitution domain and the
    -- free variables of the replacements, computed once.  The
    -- fresh name at a binder is a@(1 + max of these, the binder,
    -- and the body), which is distinct from every domain key
    -- (hence every key of the shrinking m'), every replacement
    -- variable, and every body variable -- the same set the
    -- former a0, a1, ... search scanned repeatedly.
    rngIdx = maximum (-1 : map aIndex (M.keys rngVars))
    domIdx = maximum (-1 : map aIndex (M.keys mp))
    go m e =
      case e of
        Var i -> fromMaybe e (M.lookup i m)
        App f a -> App (go m f) (go m a)
        Lit _ -> e
        Lam i b ->
          let m' = M.delete i m
          in  if M.null m' then e
              else if isJust (M.lookup i rngVars) then
                let j = mkIdent ("a" ++ show (1 + maximum (rngIdx : domIdx : aIndex i : map aIndex (allVarsExp b))))
                in  Lam j (go m' (substExp i (Var j) b))
              else
                Lam i (go m' b)

-- This naive freeVars seems to be the fastest.
freeVars :: Exp -> [Ident]
freeVars ae =
  case ae of
    Var i -> [i]
    App f a -> freeVars f ++ freeVars a
    Lam i e -> deleteAllBy (==) i (freeVars e)
    Lit _ -> []

allVarsExp :: Exp -> [Ident]
allVarsExp ae =
  case ae of
    Var i -> [i]
    App f a -> allVarsExp f ++ allVarsExp a
    Lam i e -> i : allVarsExp e
    Lit _ -> []

lams :: [Ident] -> Exp -> Exp
lams xs e = foldr Lam e xs

apps :: Exp -> [Exp] -> Exp
apps f = foldl App f

-- Encoding for 'foreign export' definitions.
type IsJavascript = Bool

mkForExp :: IsJavascript -> Exp -> CType -> Exp
mkForExp js e t = app2 cfe e cty
  where cty = Lit $ LCType t
        cfe = litPrim $ if js then "FEJS" else "FE"

getForExp :: Exp -> Maybe (IsJavascript, Exp, CType)
getForExp (App (App (Lit (LPrim (POther "FE"))) e) (Lit (LCType t))) = Just (False, e, t)
getForExp (App (App (Lit (LPrim (POther "FEJS"))) e) (Lit (LCType t))) = Just (True, e, t)
getForExp _ = Nothing
