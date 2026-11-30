{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}
module MicroHs.EncodeData(
  SPat(..),
  encConstr,
  encCase,
  encIf,
  encList,
  encTuple,
  encTupleSel,
  getEncIf,
  maxConstructors,
  maxFields,
  ) where
import qualified Prelude(); import MHSPrelude
import Data.Ord(comparing)
import Data.List(sortBy, intersect, elemIndex)
import MicroHs.Error(mhsError)
import MicroHs.Exp
import MicroHs.Expr(Con(..), Lit(..), PrimOp(..), impossible)
import MicroHs.Ident
--import Debug.Trace

--
-- Encoding of constructors and case
--
-- The scrutinee is the last argument, so that \x -> case x of ... eta reduces.
--   Dense:   D_a0_..._a{m-1} f0 ... f{m-1} e      (ak is the number of fields of constructor k)
--   Sparse:  E_k1_n1_..._km_nm d f1 ... fm e      (arm fi is for constructor ki with ni fields,
--                                                  sorted by constructor number)
-- The runtime does not need the arities, but they make it possible to
-- turn the combinator code back into lambda expressions.  The constructor
-- numbers of a sparse case are part of the combinator, so they cannot be
-- separated from it by bracket abstraction.

-- The runtime keeps a constructor number, and the number of arms of a case,
-- in 11 bits, and the number of fields in 8 bits (see src/runtime/eval.c).
-- The type checker checks data types against these limits; the checks
-- below catch anything else, e.g., very big tuples.
maxConstructors :: Int
maxConstructors = 2047

maxFields :: Int
maxFields = 255

checkCons :: Int -> a -> a
checkCons m a | m > maxConstructors = mhsError $ "too many constructors, " ++ show m ++ ", the maximum is " ++ show maxConstructors
              | otherwise = a

checkFields :: Int -> a -> a
checkFields n a | n > maxFields = mhsError $ "too many fields in a constructor or tuple, " ++ show n ++ ", the maximum is " ++ show maxFields
                | otherwise = a

data SPat = SPat Con [Ident]    -- simple pattern
--  deriving(Show, Eq)

-- The exact point where we switch from dense to sparse case isn't critical.
-- It's roughly the same around the current point.
encCase :: Exp -> [(SPat, Exp)] -> Exp -> Exp
encCase var pes _ | Just e <- encSelect var pes = e
                  | Just e <- encUpdate var pes = e
encCase var pes@((SPat (ConData cs _ _ _) _, _) : _) dflt =
  let m = length cs                    -- number of constructors
      a = length pes                   -- number of present arms
      encCaseDense = apps (cCaseD (map snd cs)) (map arm cs ++ [var])
        where arm (c, k) =
                head $ [ lams xs e | (SPat (ConData _ i _ _) xs, e) <- pes, c == i ] ++
                       [ lams (replicate k dummyIdent) dflt ]

  in  if m > 4 && 3*m > 4*a then  -- more than 4 constructors and less than 75% (=3/4) filled
        encCaseSparse var pes dflt
      else
        encCaseDense
encCase _ _ _ = impossible

encCaseSparse :: Exp -> [(SPat, Exp)] -> Exp -> Exp
encCaseSparse var pes dflt =
  --trace ("sparse " ++ show (m, a)) encCaseDense
  let pes' = sortBy (comparing fst) [(conNo c, (xs, e)) | (SPat c xs, e) <- pes]
  in  apps (cCaseS [ (k, length xs) | (k, (xs, _)) <- pes' ])
           (dflt : [ lams xs e | (_, (xs, e)) <- pes' ] ++ [var])


-- Recognize a record update, i.e., a case on a single constructor C that
-- rebuilds the scrutinee with one lazy field changed:
--   case r of C x1 ... xn -> C x1 ... e ... xn          ==>  U_n_j r e
--   case r of C x1 ... xn -> \ v -> C x1 ... v ... xn   ==>  \ v -> U_n_j r v
-- where the C on the right is the same constructor as in the pattern, no xi is
-- free in e, and r is a variable.
-- U_n_j shares the part of the record before field j.
encUpdate :: Exp -> [(SPat, Exp)] -> Maybe Exp
encUpdate var@(Var r) [(SPat (ConData [(_, n)] c _ ss) xs, rhs)] | n > 0, n <= maxFields =
  case rhs of
    Lam v body | v /= r, Just (j, Var v') <- changed (Just v) body, v' == v
               -> Just $ Lam v $ app2 (cUpd j) var (Var v)
    _          | Just (j, e) <- changed Nothing rhs, null (freeVars e `intersect` xs)
               -> Just $ app2 (cUpd j) var e
    _          -> Nothing
  where
    cUpd j = Lit $ LPrim $ PUpd n j
    strict j = or (take 1 (drop j ss))
    -- The rhs must be C applied to the xi, except for one lazy field j.
    -- A variable bound by the lambda (mv) is never an xi.
    changed mv e =
      case spine e [] of
        (Var c', as) | c' == c, length as == n
                     , [(j, a)] <- [ (j, a) | (j, a, x) <- zip3 [0..] as xs, not (isX a x) ]
                     , not (strict j) -> Just (j, a)
        _ -> Nothing
      where isX (Var y) x = y == x && Just x /= mv
            isX _ _ = False
    spine (App f a) as = spine f (a : as)
    spine f as = (f, as)
encUpdate _ _ = Nothing

-- Recognize a field selection, i.e., a case on a single constructor that
-- returns one of the fields:
--   case r of C x0 ... x{n-1} -> xj   ==>  F_n_j r
-- F_n_j allocates nothing, it just picks the field.
encSelect :: Exp -> [(SPat, Exp)] -> Maybe Exp
encSelect var [(SPat (ConData [(_, n)] _ _ _) xs, Var x)]
  | n > 0, n <= maxFields, Just j <- elemIndex x xs = Just $ App (cSel n j) var
encSelect _ _ = Nothing

cSel :: Int -> Int -> Exp
cSel n j = Lit $ LPrim $ PSel n j

-- constructor k out of m
encConstr :: Int -> Int -> [Bool] -> Exp
encConstr k _m ss | or ss     = encConstrStrict k ss
                  | otherwise = encConstrLazy   k (length ss)

-- constructor k out of m
encConstrStrict :: Int -> [Bool] -> Exp
encConstrStrict k ss =
  let n = length ss         -- constructor arity
      xs = [mkIdent ("$x" ++ show j) | j <- [0 .. n-1] ]
      strict (False:ys) (_:is) e = strict ys is e
      strict (True :ys) (x:is) e = app2 (litPrim "seq") (Var x) (strict ys is e)
      strict _          _      e = e
  in  lams xs $ strict ss xs $ apps (cCon k n) (map Var xs)

-- Constructor k, with n arguments
encConstrLazy :: Int -> Int -> Exp
encConstrLazy k n = cCon k n

-- Special case of encCase
encIf :: Exp -> Exp -> Exp -> Exp
encIf c t e = apps (cCaseD [0, 0]) [e, t, c]

-- Recognize an encoded if, see encIf.
getEncIf :: Exp -> Maybe (Exp, Exp, Exp)
getEncIf (App (App (App (Lit (LPrim (PCaseD [0, 0]))) e) t) c) = Just (c, t, e)
getEncIf _ = Nothing

encList :: [Exp] -> Exp
encList = foldr (app2 cCons) cNil

cNil :: Exp
cNil = encConstrLazy 0 0

cCons :: Exp
cCons = encConstrLazy 1 2

encTuple :: [Exp] -> Exp
encTuple es = apps (encConstrLazy 0 (length es)) es

encTupleSel :: Int -> Int -> Exp -> Exp
encTupleSel m n tup = checkFields n $ App (cSel n m) tup

-- A dense case, given the number of fields of each constructor.
cCaseD :: [Int] -> Exp
cCaseD as = checkCons (length as) $ foldr checkFields (Lit $ LPrim $ PCaseD as) as

-- A sparse case, given the constructor number and number of fields of each arm.
cCaseS :: [(Int, Int)] -> Exp
cCaseS kns = checkCons (length kns) $ foldr (\ (k, n) -> checkCons (k + 1) . checkFields n) (Lit $ LPrim $ PCaseS kns) kns

cCon :: Int -> Int -> Exp
cCon k n = checkCons (k + 1) $ checkFields n $ Lit $ LPrim $ PCon k n

conNo :: Con -> Int
conNo (ConData cks i _ _) = length $ takeWhile ((/= i) . fst) cks
conNo _ = undefined
