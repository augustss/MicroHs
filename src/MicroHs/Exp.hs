{-# OPTIONS_GHC -Wno-unused-imports #-}
-- Copyright 2023 Lennart Augustsson
-- See LICENSE file for full license.
module MicroHs.Exp(
  Exp(..),
  substExp,
  app2, app3,
  allVarsExp, freeVars,
  lams, apps,
  mkForExp, getForExp, IsJavascript,
  litPrim,
  ) where
import qualified Prelude(); import MHSPrelude
import Data.Char
import Data.List
import MicroHs.Ident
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

substExp :: Ident -> Exp -> Exp -> Exp
substExp si se ae =
  case ae of
    Var i -> if i == si then se else ae
    App f a -> App (substExp si se f) (substExp si se a)
    Lam i e -> if si == i then
                 ae
               else if i `elem` freeVars se then
                 let
                   index v = case unIdent v of
                               'a' : ds@(_:_) | all isDigit ds -> foldl (\ k c -> 10 * k + ord c - ord '0') 0 ds
                               _ -> -1 :: Int
                   j = mkIdent ("a" ++ show (1 + maximum (map index (si : allVarsExp se ++ allVarsExp e))))
                 in
                   --trace ("substExp " ++ show [si, i, j]) $
                   Lam j (substExp si se (substExp i (Var j) e))
               else
                   Lam i (substExp si se e)
    Lit _ -> ae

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
