module Mhs.JIT where
import Data.Maybe
import Foreign.Ptr(Ptr)
import Mhs.Control.Monad.State
import Mhs.Extract(Cell)
import Mhs.Reflect
import Mhs.Text.PrettyPrint.HughesPJLiteClass

type RegNo = Int
type ArgNo = Int

data Label = Label Int
  deriving (Show)

data Reg = RPtr RegNo | RInt RegNo | APtr ArgNo | HPtr (Ptr Cell)
  deriving (Show)

data AOp = AAdd | ASub | AMul | AQuot | ARem
  deriving (Show)

data COp = CLT | CLE | CGT | CGE | CEQ | CNE
  deriving (Show)

data Insn
  = MkAp Reg Reg Reg
  --x | Move Reg Reg
  | MkInt Reg Reg
  | MkCon Reg Int Int
  | LitInt Reg Int
  | GetInt Reg Reg
  | Arith2 AOp Reg Reg Reg
  | CBranch COp Reg Reg Label Label    -- true & false labels
  | Branch Label
  | Eval Reg Reg
  | Enter
  | Ret Reg
  deriving (Show)

data BBlock = BBlock Label [Insn]
  deriving (Show)

data CProg = CProg [BBlock]
  deriving (Show)

instance Pretty Label where
  pPrintPrec _ _ (Label i) = text $ "L" ++ show i

instance Pretty Reg where
  pPrintPrec _ _ (RPtr i) = text $ "%p" ++ show i
  pPrintPrec _ _ (RInt i) = text $ "%i" ++ show i
  pPrintPrec _ _ (APtr i) = text $ "%a" ++ show i
  pPrintPrec _ _ (HPtr i) = text $ "%h" ++ show i

instance Pretty Insn where
  pPrintPrec l _ (MkAp r1 r2 r3) = insn2 l "MKAP" r1 r2 r3
  pPrintPrec l _ (MkInt r1 r2)   = insn1 l "MKINT" r1 r2
  pPrintPrec l _ (MkCon r1 r2 r3) = insn2 l "MKCON" r1 r2 r3
  pPrintPrec l _ (LitInt r1 r2)  = insn1 l "LITINT" r1 r2
  pPrintPrec l _ (GetInt r1 r2)  = insn1 l "GETINT" r1 r2
  pPrintPrec l _ (Arith2 op r1 r2 r3)  = insn2 l (tail (show op)) r1 r2 r3
  pPrintPrec l _ (CBranch op r1 r2 l1 l2) =
    text ('B' : tail (show op)) <> parens (pPrintPrec l 0 r1 <> text "," <> pPrintPrec l 0 r2) <+>
    pPrintPrec l 0 l1 <+> pPrintPrec l 0 l2
  pPrintPrec l _ (Branch l1) = text "BR" <+> pPrintPrec l 0 l1
  pPrintPrec l _ (Eval r1 r2) = insn1 l "EVAL" r1 r2
  pPrintPrec _ _ Enter = text "ENTER"
  pPrintPrec l _ (Ret r) = text "RET" <+> pPrintPrec l 0 r

insn1 :: (Pretty a, Pretty b) => PrettyLevel -> String -> a -> b -> Doc
insn1 l s a b =
  pPrintPrec l 0 a <+> text ":=" <+>
  text s <> parens (pPrintPrec l 0 b)

insn2 :: (Pretty a, Pretty b, Pretty c) => PrettyLevel -> String -> a -> b -> c -> Doc
insn2 l s a b c =
  pPrintPrec l 0 a <+> text ":=" <+>
  text s <> parens (pPrintPrec l 0 b <> text "," <> pPrintPrec l 0 c)

instance Pretty BBlock where
  pPrintPrec l _ (BBlock l1 is) =
    vcat $ (pPrintPrec l 0 l1 <> text ":") : map (nest 2 . pPrintPrec l 0) is

instance Pretty CProg where
  pPrintPrec l _ (CProg bs) = vcat $ map (pPrintPrec l 0) bs

type HeapTable = [(String, Ptr Cell)]

genProg :: (Prog, HeapTable) -> CProg
genProg (prog, refs) =
  case decompile prog of
    Prog [(f, body)] (Var f') | f == f' -> genExp refs (getLams body)
    _ -> error $ "genProg: not yet " ++ prettyShow prog

getLams :: Exp -> ([Ident], Exp)
getLams = loop []
  where loop is (Lam i e) = loop (is ++ [i]) e
        loop is e = (is, e)

data St = St {
  vars :: [(String, Reg)],
  uniq :: Int,
  insns :: [Insn],
  bblocks :: [BBlock]
  }
  deriving (Show)
type S a = State St a

emit :: Insn -> S ()
emit insn = modify $ \ st -> st{ insns = insn : insns st }

closeBlk :: S ()
closeBlk = modify $ \ st -> st{ insns = [], bblocks = bblocks st ++ [BBlock (Label 0) $ reverse $ insns st] }

genExp :: HeapTable -> ([Ident], Exp) -> CProg
genExp refs (is, e) = CProg $ bblocks $ execState (genR e) (St m 0 [] [])
 where
   m = zip is (map APtr [0..]) ++ [(s, HPtr p) | (s, p) <- refs]

genR :: Exp -> S ()
genR (Case e pes me) = do
  l <- newLabel
  emit $ PUSHRET l
  emit $ TAILEVAL
genR e = do
  r <- genE e
  emit $ Ret r
  closeBlk

genE :: Exp -> S Reg
genE (Var s) = fromMaybe (error $ "Var " ++ show s) . lookup s <$> gets vars
genE (Lam _ _) = error "genE Lam"
genE e@(App _ _) = do
  r2 <- getC e
  r1 <- newReg
  emit $ Eval r1 r2
  return r1
genE (Con i j) = do
  r <- newReg
  emit $ MkCon i j
  return r
genE (Case _ _ _) = error "genE Case"
genE (Let _ _) = error "genE Let"
genE (Array _) = error "genE Array"
