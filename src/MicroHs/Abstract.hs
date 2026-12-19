module MicroHs.Abstract(
  compileOpt,
  -- reduce,
  ) where
import qualified Prelude(); import MHSPrelude
import MicroHs.Ident
import qualified MicroHs.IdentMap as M
import MicroHs.Exp
import MicroHs.Expr(Lit(..), PrimOp(..))

--
-- Used combinators
--   * indicates that the implementation uses an indirection
--   A indicates allocation in the implementation
-- S  x y z   = x z (y z)             A
-- K  x y     = x                     *
-- I  x       = x                     *
-- B  x y z   = x (y z)               A
-- C  x y z   = x z y                 A
-- S' x y z w = x (y w) (z w)         A
-- B' x y z w = x y (z w)             A
-- C' x y z w = x (y w) z             A
-- A  x y     = y                     *
-- U  x y     = y x
-- n@(Y x)    = x n
-- Z  x y z   = x y
-- P  x y z   = z x y                 A
-- R  x y z   = y z x                 A
-- O  x y z w = w x y                 A
-- K2 x y z   = x                     *
-- K3 x y z w = x                     *
-- K4 x y z w v = x                   *
-- C'B x y z w = x z (y w)            A
--

data MaybeApp = NotApp | IsApp Exp Exp

getApp :: Exp -> MaybeApp
getApp ae =
  case ae of
    App f a -> IsApp f a
    _       -> NotApp

isK :: Exp -> Bool
isK ae =
  case ae of
    Lit (LPrim PK) -> True
    _ -> False

isI :: Exp -> Bool
isI ae =
  case ae of
    Lit (LPrim PI) -> True
    _ -> False

isB :: Exp -> Bool
isB ae =
  case ae of
    Lit (LPrim PB) -> True
    _ -> False

isC :: Exp -> Bool
isC ae =
  case ae of
    Lit (LPrim PC) -> True
    _ -> False

isC' :: Exp -> Bool
isC' ae =
  case ae of
    Lit (LPrim PC') -> True
    _ -> False

isY :: Exp -> Bool
isY ae =
  case ae of
    Lit (LPrim PY) -> True
    _ -> False

isZ :: Exp -> Bool
isZ ae =
  case ae of
    Lit (LPrim PZ) -> True
    _ -> False

isK2 :: Exp -> Bool
isK2 ae =
  case ae of
    Lit (LPrim PK2) -> True
    _ -> False

isK3 :: Exp -> Bool
isK3 ae =
  case ae of
    Lit (LPrim PK3) -> True
    _ -> False

cI :: Exp
cI = Lit (LPrim PI)

cK :: Exp
cK = Lit (LPrim PK)

cS :: Exp
cS = Lit (LPrim PS)

cP :: Exp
cP = Lit (LPrim PP)

cC :: Exp
cC = Lit (LPrim PC)

--------------------

-- Annotated expression for innermost-first bracket abstraction.
-- Each enclosing lambda gets a De Bruijn level d = 0, 1, ...;
-- closed subexpressions (globals, literals, closed apps) stay plain Exp
-- at level -1.  When abstracting level d, no level > d can remain, so
-- variable d occurs free in a subtree iff its max level equals d.
data AExp
  = AClosed Exp
  | AVar Int
  | AApp Int AExp AExp

lvlA :: AExp -> Int
lvlA (AClosed _)  = -1
lvlA (AVar k)     = k
lvlA (AApp m _ _) = m

acI, acK, acS, acB, acC, acP, acO, acS', acC' :: AExp
acI  = AClosed cI
acK  = AClosed cK
acS  = AClosed cS
acB  = AClosed (Lit (LPrim PB))
acC  = AClosed cC
acP  = AClosed cP
acO  = AClosed (Lit (LPrim PO))
acS' = AClosed (Lit (LPrim PS'))
acC' = AClosed (Lit (LPrim PC'))

aAppA :: AExp -> AExp -> AExp
aAppA (AClosed f) (AClosed a) = AClosed (App f a)
aAppA f@(AClosed _) a         = AApp (lvlA a) f a
aAppA f a@(AClosed _)         = AApp (lvlA f) f a
aAppA f a                     = AApp (max (lvlA f) (lvlA a)) f a

aApp2A :: AExp -> AExp -> AExp -> AExp
aApp2A c x y = aAppA (aAppA c x) y

aApp3A :: AExp -> AExp -> AExp -> AExp -> AExp
aApp3A c x y z = aAppA (aApp2A c x y) z

aKA :: AExp -> AExp
aKA (AClosed e) = AClosed (App cK e)
aKA e           = AApp (lvlA e) acK e

data MaybeAppA = NotAppA | IsAppA AExp AExp

getAppA :: AExp -> MaybeAppA
getAppA (AApp _ f a)        = IsAppA f a
getAppA (AClosed (App f a)) = IsAppA (AClosed f) (AClosed a)
getAppA _                   = NotAppA

isKA :: AExp -> Bool
isKA (AClosed (Lit (LPrim PK))) = True
isKA _                          = False

isIA :: AExp -> Bool
isIA (AClosed (Lit (LPrim PI))) = True
isIA _                          = False

isBA :: AExp -> Bool
isBA (AClosed (Lit (LPrim PB))) = True
isBA _                          = False

isCA :: AExp -> Bool
isCA (AClosed (Lit (LPrim PC))) = True
isCA _                          = False

isYA :: AExp -> Bool
isYA (AClosed (Lit (LPrim PY))) = True
isYA _                          = False

isPA :: AExp -> Bool
isPA (AClosed (Lit (LPrim PP))) = True
isPA _                          = False

compileOpt :: Exp -> Exp
compileOpt = improveT . compileExp

compileExp :: Exp -> Exp
compileExp ae =
  case ae of
    App f a -> App (compileExp f) (compileExp a)
    Lam x a ->
      case abstractA 0 (compileExpA 0 (M.singleton x 0) a) of
        AClosed e -> e
        _         -> error $ "MicroHs.Abstract.compileExp: unabstracted variable in " ++ showIdent x
    _       -> ae

compileExpA :: Int -> M.Map Int -> Exp -> AExp
compileExpA d env ae =
  case ae of
    Var y ->
      case M.lookup y env of
        Nothing -> AClosed ae
        Just k  -> AVar k
    App f a -> aAppA (compileExpA d env f) (compileExpA d env a)
    Lam x a ->
      let d' = d + 1
      in  abstractA d' (compileExpA d' (M.insert x d' env) a)
    Lit _ -> AClosed ae

abstractA :: Int -> AExp -> AExp
abstractA d ae =
  case ae of
    AClosed e -> AClosed (App cK e)
    AVar k    -> if k == d then acI else AApp k acK ae
    AApp m f a
      | m < d      -> AApp m acK ae
      | lvlA f < d -> aSKL f (abstractA d a)
      | lvlA a < d -> aSKR (abstractA d f) a
      | otherwise  -> aSA (abstractA d f) (abstractA d a)

-- aSKL e1 a2 == aSA (aKA e1) a2
aSKL :: AExp -> AExp -> AExp
aSKL e1 a2 =
  case getAppA a2 of
    IsAppA k2 e2 ->
      if isKA k2 then
        aKA (aAppA e1 e2)
      else
        aBA e1 a2
    NotAppA ->
      if isIA a2 then
        e1
      else
        aBA e1 a2

-- aSKR a1 e2 == aSA a1 (aKA e2)
aSKR :: AExp -> AExp -> AExp
aSKR a1 e2 =
  if isKA a1 then acI else
    case getAppA a1 of
      IsAppA k1 e1 ->
        if isKA k1 then
          aKA (aAppA e1 e2)
        else
          aCA a1 e2
      NotAppA -> aCA a1 e2

aSA :: AExp -> AExp -> AExp
aSA a1 a2 =
 if isKA a1 then acI else
  let
    r = aS2A a1 a2
  in
    case getAppA a1 of
      NotAppA -> r
      IsAppA k1 e1 ->
        if isKA k1 then
          aSKL e1 a2
        else
          r

aS2A :: AExp -> AExp -> AExp
aS2A a1 a2 =
  case getAppA a2 of
    NotAppA -> aS3A a1 a2
    IsAppA k2 e2 ->
      if isKA k2 then
        aCA a1 e2
      else
        aS3A a1 a2

aS3A :: AExp -> AExp -> AExp
aS3A a1 a2 =
  let
    r = aApp2A acS a1 a2
  in
    case getAppA a1 of
      NotAppA -> r
      IsAppA be1 e2 ->
        case getAppA be1 of
          NotAppA -> r
          IsAppA b1 e1 ->
            if isBA b1 then
              aS'A e1 e2 a2
            else
              r

{-
--aS e1 e2 | trace ("S (" ++ toString e1 ++ ") (" ++ toString e2 ++ ")") False = undefined
aS CK              _           = CI                -- S K e           = I
aS (App CK e1)     (App CK e2) = aK (App e1 e2)    -- S (K e1) (K e2) = K (e1 e2)
aS (App CK e1)     CI          = e1                -- S (K e1) I      = e1
aS (App CK e1)     e2          = cB e1 e2          -- S (K e1) e2     = B e1 e2
aS e1              (App CK e2) = aC e1 e2          -- S e1     (K e2) = C e1 e2
aS (App (App CB e1) e2) e3     = aS' e1 e2 e3      -- S (B e1 e2) e3  = S' e1 e2 e3
aS e1 e2                       = App2 CS e1 e2
-}

aCA :: AExp -> AExp -> AExp
aCA a1 e3 =
  let
    r = aC2A a1 e3
  in
    case getAppA a1 of
      NotAppA -> r
      IsAppA x1 e2 ->
        case getAppA x1 of
          NotAppA -> r
          IsAppA bc e1 ->
            if isBA bc then
              aC'A e1 e2 e3
            else if isCA bc && isIA e1 then
              aApp2A acP e2 e3
--            else if isC bc && isC e1 then
--              app2 cR e2 e3
            else
              r

aC2A :: AExp -> AExp -> AExp
aC2A a1 a2 = aApp2A acC a1 a2

{-
aC (App (App CB e1) e2) e3          = aC' e1 e2 e3      -- C (B e1 e2) e3  = C' e1 e2 e3
aC (Var op)             e2 | Just op' <- lookup op flipOps = App (Var op') e2 -- C op e = flip-op e
aC (App (App C' CI) e2) e3          = app2 CP e2 e3
aC (App (App C' C') e2) e3          = app2 CR e2 e3
aC e1                   e2          = app2 C' e1 e2
-}

aBA :: AExp -> AExp -> AExp
aBA a1 a2 =
  let
    r = aB2A a1 a2
  in
    case getAppA a1 of
      NotAppA -> r
      IsAppA cb ck ->
        if isBA cb && isKA ck && isPA a2 then
          acO
        else
          r

aB2A :: AExp -> AExp -> AExp
aB2A a1 a2 =
  let
    r = aB3A a1 a2
  in
    case getAppA a2 of
      IsAppA x1 x2 ->
        case getAppA x1 of
          IsAppA cb ck ->
            if isYA a1 && isBA cb && isKA ck then
              x2
            else
              r
          NotAppA ->
            if isCA a1 && isCA x1 && isIA x2 then
              acP
            else
              r
      NotAppA -> r

aB3A :: AExp -> AExp -> AExp
aB3A a1 a2 =
  if isIA a1 then
    a2
  else
    aApp2A acB a1 a2

{-
aB (App CB CK) CP             = CO -- Cons
aB CY          (App (App CB CK) e) = e  -- B Y (B K e) = e
aB C'          (App C' CI)    = CP -- Pair
aB CI          e              = e  -- B I e = e
aB e1          e2             = app2 CB e1 e2
-}

aS'A :: AExp -> AExp -> AExp -> AExp
aS'A e1 e2 e3 = aApp3A acS' e1 e2 e3

aC'A :: AExp -> AExp -> AExp -> AExp
aC'A e1 e2 e3 = aApp3A acC' e1 e2 e3

-- Note: C'B still loses some full laziness.
-- B' (B B x y = B (x y)) and Z (B K x y = K (x y)) preserve full laziness
-- in the evaluator: when saturated, they overwrite the partial application
-- node in place with B (x y) or K (x y) at zero extra allocation, so all
-- uses of a shared partial application share x y.
-- C'B (C' B x y z = B (x z) y) cannot do this without allocating an extra
-- cell for (B (x z)), and doing so (or dropping the rewrite) hurts
-- self-compile because the extra sharing keeps more cells live.
-- A better fix for C'B would be to float out the expressions that can do
-- work, e.g., saturated applications, before bracket abstraction, as a let
-- just outside the innermost lambda that binds one of their free variables.
-- The shared value is then an argument node, and these combinators only
-- rebuild cheap partial applications.  For this to work, eLet in
-- MicroHs.Desugar must not substitute such a let back under the lambda.
improveT :: Exp -> Exp
improveT ae =
  case getApp ae of
    NotApp -> ae
    IsApp f a ->
      let
        ff = improveT f
        aa = improveT a
      in
        if isK ff && isI aa then
          Lit (LPrim PA)
{- Using I x --> x does not improve things.
        else if isI ff then
          aa
-}
        else if isB ff && isK aa then
          Lit (LPrim PZ)
        else if isC ff && isI aa then
          Lit (LPrim PU)
        else if isB ff && isB aa then
          Lit (LPrim PB')
        else if isC ff && isC aa then
          Lit (LPrim PR)
        else if isC' ff && isB aa then
          Lit (LPrim PC'B)
        else if isZ ff && isK aa then
          Lit (LPrim PK2)
        else if isZ ff && isK2 aa then
          Lit (LPrim PK3)
        else if isZ ff && isK3 aa then
          Lit (LPrim PK4)
        else
          let
            def =
              case getApp aa of
                IsApp ck e ->
                  if isY ff && isK ck then
                    e
                  else
                    kApp ff aa
                NotApp -> kApp ff aa
          in
            def
{-
            case getApp ff of
              IsApp xf xa ->
                if isK xf then
                  xa
                else
                  def
              NotApp -> def
-}


kApp :: Exp -> Exp -> Exp
kApp f@(Lit (LPrim PK)) a@(App (Lit (LPrim k)) x) =
  case k of
    PK  -> App (Lit (LPrim PK2)) x
    PK2 -> App (Lit (LPrim PK3)) x
    PK3 -> App (Lit (LPrim PK4)) x
    _   -> App f a
kApp f a = App f a

{-
-- K I      -->  A
-- C I      -->  T
-- B B      -->  B'
-- Y (K e)  -->  e
-- K x y    -->  x
improveT (App f a) =
  case (improveT f, improveT a) of
    (CK,                     CI) -> CA
--    (CI,                      e) -> e
    (CY,               App CK e) -> e
--    (App CK e1,              e2) -> e1
    (e1,                     e2) -> App e1 e2
improveT e = e
-}

--------
-- Possible additions
--
-- Added:
--  R = C C
--  R x y z = (C C x y) z = C y x z = y z x
--
--  Q = C I
--  Q x y z = (C I x y) z = I y x z = y x z
--
-- Added:
--  Z = B K
--  Z x y z = B K x y z = K (x y) z = x y
--
--  ZK = Z K
--  ZK x y z = Z K x y z = (K x) z = x
--
--  C'B = C' B
--  C'B x y z w = C' B x y z w = B (x z) y w = x z (y w)

--  B (B e) x y z = B e (x y) z = e (x y z)
--
--  B' :: (a -> b -> c) -> a -> (d -> b) -> d -> c
--  B' k f g x = k f (g x)
--
-- Common:
--  817: C' B
--  616: B Z
--  531: C' C
--  352: Z K
--  305: C' S
--
--  BZ = B Z
--  BZ x y z w = B Z x y z w = Z (x y) z w = x y z
--
--  C'C = C' C
--  C'C x y z w = C' C x y z w = C (x z) y w = x z w y
--
--  C'B P x y z w = P y (x z) w = w y (x z)

{- This makes very little difference.
   There are only 2 reductions in the entire compiler.
reduce :: Exp -> Exp
reduce e = red e []
  where
    isPrim p (Lit (LPrim p')) = p == p'
    isPrim _ _ = False
    -- No duplication, nor cycles, so no S, S', Y
    red (App f a) as                      = red f (reduce a : as)
    red f (x:as)         | isI          f && xxx "I" = red x as
    red f (x:y:as)       | isPrim PA   f && xxx "A" = red y as
                         | isPrim PU   f && xxx "U" = red y (x : as)
                         | isK          f && xxx "K" = red x as
    red f (x:y:z:as)     | isB          f && xxx "B" = red x (App y z : as)
                         | isC          f && xxx "C" = red x (z : y : as)
                         | isPrim PZ   f && xxx "Z" = red x (y : as)
                         | isP          f && xxx "P" = red z (x : y : as)
                         | isPrim PR   f && xxx "R" = red y (z : x : as)
                         | isPrim PK2  f && xxx "K2" = red x as
    red f (x:y:z:w:as)   | isPrim PB'  f && xxx "B'" = red x (y : App z w : as)
                         | isPrim PC'  f && xxx "C'" = red x (App y w : z : as)
                         | isPrim PO   f && xxx "O" = red w (x : y : as)
                         | isPrim PK3  f && xxx "K3" = red x as
                         | isPrim PC'B f && xxx "C'B" = red x (z : App y w : as)
    red f (x:_:_:_:_:as) | isPrim PK4  f && xxx "K4" = red x as

    red f as                              = foldl App f as

    xxx s = trace s True
-}
