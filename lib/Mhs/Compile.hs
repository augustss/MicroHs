-- Copyright 2026 Lennart Augustsson
-- See LICENSE file for full license.
module Mhs.Compile
  ( compile
  , compileIO
  , compileDiag
  , compileAfter
  , mkJit
  , jitHelpers
  , JitHelpers(..)
  , getJitHelpers
  ) where
import qualified Prelude(); import MiniPrelude
import Control.Monad(unless, when)
import Data.Bits((.|.), (.&.), shiftL, shiftR, xor)
import Data.Double(castDoubleToWord64)
import Data.Float(castFloatToWord32)
import Data.IORef(newIORef, readIORef, writeIORef)
import Data.List(elemIndex, nub)
import Data.Maybe(isJust, maybeToList)
import Data.Word(Word8, Word32, Word64)
import Foreign.C.String(CString, withCString)
import Foreign.Marshal.Array(withArray)
import Foreign.Ptr(Ptr, nullPtr, ptrToWordPtr)
import Foreign.Storable(peekByteOff, sizeOf)
import Numeric(showHex)
import Primitives(IOArray, AnyType, primArrAlloc, primArrWrite)
import System.IO.Unsafe(unsafePerformIO)
import Unsafe.Coerce(unsafeCoerce)
import Mhs.Extract(Cell, Comb(..), Info(jitDescRefs, dInt, dInt64, dDbl, dFlt32), NodePtr(..), encodeNodePtr, extract, extractionProg, info, nodeAddr, tagName)
import Mhs.Reflect(Exp(..), Literal(..), Pat(..), Prog(..), decompile)

primMkJit :: forall a . Ptr Word32 -> Int -> Int -> IOArray AnyType -> Maybe a -> IO a
primMkJit = _primitive "IO.mkjit"

primJitHelpers :: IO (Ptr ())
primJitHelpers = _primitive "IO.jithelpers"

primNumTags :: IO Int
primNumTags = _primitive "IO.numtags"

primMkJitStub :: Ptr Word32 -> Int -> IO (Ptr (), AnyType)
primMkJitStub = _primitive "IO.mkjitstub"

primSetJitRef :: Ptr () -> AnyType -> IO ()
primSetJitRef = _primitive "IO.setjitref"

primFfiNode :: CString -> IO AnyType
primFfiNode = _primitive "IO.ffinode"

primPtrToNode :: Ptr Cell -> IO AnyType
primPtrToNode = _primitive "IO.ptrtonode"

data JitHelpers = JitHelpers
  { jhEvala         :: Ptr ()
  , jhEvalaTop      :: Ptr ()
  , jhEvalaRet      :: Ptr ()
  , jhEvalaGobool   :: Ptr ()
  , jhEvalaYield    :: Ptr ()
  , jhBumpRefillAsm :: Ptr ()
  , jhAlloc1Slow    :: Ptr ()
  , jhJitYield      :: Ptr ()
  , jhStackErr      :: Ptr ()
  , jhRaiseDiv0     :: Ptr ()
  , jhRaiseOvf      :: Ptr ()
  } deriving (Show)

jitHelpers :: IO (Ptr ())
jitHelpers = primJitHelpers

getJitHelpers :: IO (Maybe JitHelpers)
getJitHelpers = do
  p <- primJitHelpers
  if p == nullPtr
    then return Nothing
    else do
      let ws = sizeOf p
          at i = peekByteOff p (i * ws)
      Just <$> (JitHelpers <$> at 0 <*> at 1 <*> at 2 <*> at 3 <*> at 4 <*> at 5 <*> at 6 <*> at 7 <*> at 8
                           <*> at 9 <*> at 10)

mkJit :: forall a . Ptr Word32 -> Int -> Int -> IOArray AnyType -> IO a
mkJit code bytes arity arr = primMkJit code bytes arity arr Nothing

getTagTable :: IO Tags
getTagTable = do
  n <- primNumTags
  entries <- mapM (\ t -> do s <- tagName t; return (s, t)) [0 .. n - 1]
  return [ (s, t) | (s@(c:_), t) <- entries, c /= '?' ]

-----------------------------------------------------------------------------
-- ARM64 instruction encoding (with mnemonics)

type Reg = Word8
type AsmInsn = (Word32, String)

regX :: Reg -> String
regX r = 'x' : show r

regW :: Reg -> String
regW r = 'w' : show r

rX0, rX1, rX2, rX8, rX9, rX10, rX11 :: Reg
rX0  = 0
rX1  = 1
rX2  = 2
rX8  = 8
rX9  = 9
rX10 = 10
rX11 = 11

rRstk, rStackPtr, rStackLimit, rGlobSlice, rBumpPtr, rBumpEnd, rDintTag, rDindTag, rLR :: Reg
rRstk      = 19
rStackPtr  = 20
rStackLimit = 21
rGlobSlice = 22
rBumpPtr   = 23
rBumpEnd   = 24
rDintTag   = 27
rDindTag   = 28
rLR        = 30

hex16 :: Word32 -> String
hex16 w = "0x" ++ showHex w ""

movReg :: Reg -> Reg -> AsmInsn
movReg rd rm =
  ( 0xAA0003E0 .|. (fromIntegral rm `shiftL` 16) .|. fromIntegral rd
  , "mov " ++ regX rd ++ ", " ++ regX rm
  )

-- mov wd, wm, which clears the upper half of xd
movRegW :: Reg -> Reg -> AsmInsn
movRegW rd rm =
  ( 0x2A0003E0 .|. (fromIntegral rm `shiftL` 16) .|. fromIntegral rd
  , "mov " ++ regW rd ++ ", " ++ regW rm
  )

-- Build a constant with as few instructions as possible: a movz (or a movn, when
-- most halfwords are 0xffff) for one halfword, and a movk for each other halfword
-- that the movz (movn) did not get right.
movImm :: Reg -> Word64 -> [AsmInsn]
movImm rd w =
  if length nonOnes < length nonZeros then
    case nonOnes of
      []     -> [movn (0, 0xFFFF)]
      h : hs -> movn h : map movk hs
  else
    case nonZeros of
      []     -> [movz (0, 0)]
      h : hs -> movz h : map movk hs
  where
    hws = [ (i, fromIntegral ((w `shiftR` (16 * i)) .&. 0xFFFF)) | i <- [0 .. 3] ] :: [(Int, Word32)]
    nonZeros = [ h | h@(_, v) <- hws, v /= 0 ]
    nonOnes  = [ h | h@(_, v) <- hws, v /= 0xFFFF ]
    enc :: Word32 -> Int -> Word32 -> Word32
    enc base i v = base .|. (fromIntegral i `shiftL` 21) .|. (v `shiftL` 5) .|. fromIntegral rd
    sh :: Int -> String
    sh i = if i == 0 then "" else ", lsl #" ++ show (16 * i)
    movz, movk, movn :: (Int, Word32) -> AsmInsn
    movz (i, v) = (enc 0xD2800000 i v, "movz " ++ regX rd ++ ", #" ++ hex16 v ++ sh i)
    movk (i, v) = (enc 0xF2800000 i v, "movk " ++ regX rd ++ ", #" ++ hex16 v ++ sh i)
    movn (i, v) = let v' = v `xor` 0xFFFF
                  in  (enc 0x92800000 i v', "movn " ++ regX rd ++ ", #" ++ hex16 v' ++ sh i)

-- Constants that take more than two instructions to build go in the literal pool.
inPool :: Word64 -> Bool
inPool w = length (movImm rX0 w) > 2

-- Load a word from the literal at pc + 4 * off.
ldrLit :: Reg -> Int -> Word32
ldrLit rt off
  | off >= -0x40000 && off < 0x40000 =
      0x58000000 .|. ((fromIntegral off .&. 0x7FFFF) `shiftL` 5) .|. fromIntegral rt
  | otherwise = error "Mhs.Compile.ldrLit: out of range"

subReg :: Reg -> Reg -> Reg -> AsmInsn
subReg rd rn rm =
  ( 0xCB000000 .|. (fromIntegral rm `shiftL` 16) .|. (fromIntegral rn `shiftL` 5) .|. fromIntegral rd
  , "sub " ++ regX rd ++ ", " ++ regX rn ++ ", " ++ regX rm
  )

addReg :: Reg -> Reg -> Reg -> AsmInsn
addReg rd rn rm =
  ( 0x8B000000 .|. (fromIntegral rm `shiftL` 16) .|. (fromIntegral rn `shiftL` 5) .|. fromIntegral rd
  , "add " ++ regX rd ++ ", " ++ regX rn ++ ", " ++ regX rm
  )

mulReg :: Reg -> Reg -> Reg -> AsmInsn
mulReg rd rn rm =
  ( 0x9B007C00 .|. (fromIntegral rm `shiftL` 16) .|. (fromIntegral rn `shiftL` 5) .|. fromIntegral rd
  , "mul " ++ regX rd ++ ", " ++ regX rn ++ ", " ++ regX rm
  )

sdivReg :: Reg -> Reg -> Reg -> AsmInsn
sdivReg rd rn rm =
  ( 0x9AC00C00 .|. (fromIntegral rm `shiftL` 16) .|. (fromIntegral rn `shiftL` 5) .|. fromIntegral rd
  , "sdiv " ++ regX rd ++ ", " ++ regX rn ++ ", " ++ regX rm
  )

udivReg :: Reg -> Reg -> Reg -> AsmInsn
udivReg rd rn rm =
  ( 0x9AC00800 .|. (fromIntegral rm `shiftL` 16) .|. (fromIntegral rn `shiftL` 5) .|. fromIntegral rd
  , "udiv " ++ regX rd ++ ", " ++ regX rn ++ ", " ++ regX rm
  )

-- msub rd, rn, rm, ra: rd := ra - rn * rm
msubReg :: Reg -> Reg -> Reg -> Reg -> AsmInsn
msubReg rd rn rm ra =
  ( 0x9B008000 .|. (fromIntegral rm `shiftL` 16) .|. (fromIntegral ra `shiftL` 10) .|. (fromIntegral rn `shiftL` 5) .|. fromIntegral rd
  , "msub " ++ regX rd ++ ", " ++ regX rn ++ ", " ++ regX rm ++ ", " ++ regX ra
  )

andReg :: Reg -> Reg -> Reg -> AsmInsn
andReg rd rn rm =
  ( 0x8A000000 .|. (fromIntegral rm `shiftL` 16) .|. (fromIntegral rn `shiftL` 5) .|. fromIntegral rd
  , "and " ++ regX rd ++ ", " ++ regX rn ++ ", " ++ regX rm
  )

orReg :: Reg -> Reg -> Reg -> AsmInsn
orReg rd rn rm =
  ( 0xAA000000 .|. (fromIntegral rm `shiftL` 16) .|. (fromIntegral rn `shiftL` 5) .|. fromIntegral rd
  , "orr " ++ regX rd ++ ", " ++ regX rn ++ ", " ++ regX rm
  )

xorReg :: Reg -> Reg -> Reg -> AsmInsn
xorReg rd rn rm =
  ( 0xCA000000 .|. (fromIntegral rm `shiftL` 16) .|. (fromIntegral rn `shiftL` 5) .|. fromIntegral rd
  , "eor " ++ regX rd ++ ", " ++ regX rn ++ ", " ++ regX rm
  )

lslReg :: Reg -> Reg -> Reg -> AsmInsn
lslReg rd rn rm =
  ( 0x9AC02000 .|. (fromIntegral rm `shiftL` 16) .|. (fromIntegral rn `shiftL` 5) .|. fromIntegral rd
  , "lsl " ++ regX rd ++ ", " ++ regX rn ++ ", " ++ regX rm
  )

lsrReg :: Reg -> Reg -> Reg -> AsmInsn
lsrReg rd rn rm =
  ( 0x9AC02400 .|. (fromIntegral rm `shiftL` 16) .|. (fromIntegral rn `shiftL` 5) .|. fromIntegral rd
  , "lsr " ++ regX rd ++ ", " ++ regX rn ++ ", " ++ regX rm
  )

asrReg :: Reg -> Reg -> Reg -> AsmInsn
asrReg rd rn rm =
  ( 0x9AC02800 .|. (fromIntegral rm `shiftL` 16) .|. (fromIntegral rn `shiftL` 5) .|. fromIntegral rd
  , "asr " ++ regX rd ++ ", " ++ regX rn ++ ", " ++ regX rm
  )

negReg :: Reg -> Reg -> AsmInsn
negReg rd rm =
  ( 0xCB0003E0 .|. (fromIntegral rm `shiftL` 16) .|. fromIntegral rd
  , "neg " ++ regX rd ++ ", " ++ regX rm
  )

mvnReg :: Reg -> Reg -> AsmInsn
mvnReg rd rm =
  ( 0xAA2003E0 .|. (fromIntegral rm `shiftL` 16) .|. fromIntegral rd
  , "mvn " ++ regX rd ++ ", " ++ regX rm
  )

-- Floating point instructions, for a Double (the d registers) or a Float
-- (the s registers).  A floating point register is given by its number.
regF :: UTy -> Reg -> String
regF UFloat r = 's' : show r
regF _      r = 'd' : show r

-- The ftype field.
fpType :: UTy -> Word32
fpType UFloat = 0x00000000
fpType _      = 0x00400000

-- fmov dd, xn (or fmov sd, wn)
fmovToFP :: UTy -> Reg -> Reg -> AsmInsn
fmovToFP t fd rn =
  ( (if t == UFloat then 0x1E270000 else 0x9E670000) .|. (fromIntegral rn `shiftL` 5) .|. fromIntegral fd
  , "fmov " ++ regF t fd ++ ", " ++ (if t == UFloat then regW rn else regX rn)
  )

-- fmov xd, dn (or fmov wd, sn, which clears the upper half of xd)
fmovFromFP :: UTy -> Reg -> Reg -> AsmInsn
fmovFromFP t rd fn =
  ( (if t == UFloat then 0x1E260000 else 0x9E660000) .|. (fromIntegral fn `shiftL` 5) .|. fromIntegral rd
  , "fmov " ++ (if t == UFloat then regW rd else regX rd) ++ ", " ++ regF t fn
  )

fpArith :: String -> Word32 -> UTy -> Reg -> Reg -> Reg -> AsmInsn
fpArith mnem opc t fd fn fm =
  ( 0x1E200000 .|. fpType t .|. opc .|. (fromIntegral fm `shiftL` 16) .|. (fromIntegral fn `shiftL` 5) .|. fromIntegral fd
  , mnem ++ " " ++ regF t fd ++ ", " ++ regF t fn ++ ", " ++ regF t fm
  )

faddF, fsubF, fmulF, fdivF :: UTy -> Reg -> Reg -> Reg -> AsmInsn
faddF = fpArith "fadd" 0x2800
fsubF = fpArith "fsub" 0x3800
fmulF = fpArith "fmul" 0x0800
fdivF = fpArith "fdiv" 0x1800

fnegF :: UTy -> Reg -> Reg -> AsmInsn
fnegF t fd fn =
  ( 0x1E214000 .|. fpType t .|. (fromIntegral fn `shiftL` 5) .|. fromIntegral fd
  , "fneg " ++ regF t fd ++ ", " ++ regF t fn
  )

-- scvtf (or ucvtf) fd, xn: from a signed (or unsigned) 64 bit integer
cvtfF :: Bool -> UTy -> Reg -> Reg -> AsmInsn
cvtfF signed t fd rn =
  ( (if signed then 0x9E220000 else 0x9E230000) .|. fpType t .|. (fromIntegral rn `shiftL` 5) .|. fromIntegral fd
  , (if signed then "scvtf " else "ucvtf ") ++ regF t fd ++ ", " ++ regX rn
  )

-- fcvtzs xd, fn: to a 64 bit integer, rounding towards 0
fcvtzsF :: UTy -> Reg -> Reg -> AsmInsn
fcvtzsF t rd fn =
  ( 0x9E380000 .|. fpType t .|. (fromIntegral fn `shiftL` 5) .|. fromIntegral rd
  , "fcvtzs " ++ regX rd ++ ", " ++ regF t fn
  )

-- fcvt fd, fn: to type t from the other floating point type
fcvtF :: UTy -> Reg -> Reg -> AsmInsn
fcvtF t fd fn =
  ( (if t == UFloat then 0x1E624000 else 0x1E22C000) .|. (fromIntegral fn `shiftL` 5) .|. fromIntegral fd
  , "fcvt " ++ regF t fd ++ ", " ++ regF (if t == UFloat then UDouble else UFloat) fn
  )

fcmpF :: UTy -> Reg -> Reg -> AsmInsn
fcmpF t fn fm =
  ( 0x1E202000 .|. fpType t .|. (fromIntegral fm `shiftL` 16) .|. (fromIntegral fn `shiftL` 5)
  , "fcmp " ++ regF t fn ++ ", " ++ regF t fm
  )

addImm :: Reg -> Reg -> Int -> AsmInsn
addImm rd rn imm
  | imm >= 0 && imm < 4096 =
      ( 0x91000000 .|. (fromIntegral imm `shiftL` 10) .|. (fromIntegral rn `shiftL` 5) .|. fromIntegral rd
      , "add " ++ regX rd ++ ", " ++ regX rn ++ ", #" ++ show imm
      )
  | otherwise = error "Mhs.Compile.addImm: out of range"

addStackW :: Reg -> AsmInsn
addStackW rm =
  ( 0x8B204000 .|. (fromIntegral rm `shiftL` 16) .|. (3 `shiftL` 10) .|. (fromIntegral rStackPtr `shiftL` 5) .|. fromIntegral rStackPtr
  , "add " ++ regX rStackPtr ++ ", " ++ regX rStackPtr ++ ", " ++ regW rm ++ ", uxtw #3"
  )

subImm :: Reg -> Reg -> Int -> AsmInsn
subImm rd rn imm
  | imm >= 0 && imm < 4096 =
      ( 0xD1000000 .|. (fromIntegral imm `shiftL` 10) .|. (fromIntegral rn `shiftL` 5) .|. fromIntegral rd
      , "sub " ++ regX rd ++ ", " ++ regX rn ++ ", #" ++ show imm
      )
  | otherwise = error "Mhs.Compile.subImm: out of range"

cmpImm64 :: Reg -> Int -> AsmInsn
cmpImm64 rn imm
  | imm >= 0 && imm < 4096 =
      ( 0xF100001F .|. (fromIntegral imm `shiftL` 10) .|. (fromIntegral rn `shiftL` 5)
      , "cmp " ++ regX rn ++ ", #" ++ show imm
      )
  | otherwise = error "Mhs.Compile.cmpImm64: out of range"

cmnImm64 :: Reg -> Int -> AsmInsn
cmnImm64 rn imm
  | imm >= 0 && imm < 4096 =
      ( 0xB100001F .|. (fromIntegral imm `shiftL` 10) .|. (fromIntegral rn `shiftL` 5)
      , "cmn " ++ regX rn ++ ", #" ++ show imm
      )
  | otherwise = error "Mhs.Compile.cmnImm64: out of range"

cmpImm32 :: Reg -> Int -> AsmInsn
cmpImm32 rn imm
  | imm >= 0 && imm < 4096 =
      ( 0x7100001F .|. (fromIntegral imm `shiftL` 10) .|. (fromIntegral rn `shiftL` 5)
      , "cmp " ++ regW rn ++ ", #" ++ show imm
      )
  | otherwise = error "Mhs.Compile.cmpImm32: out of range"

subsImm32 :: Reg -> Reg -> Int -> AsmInsn
subsImm32 rd rn imm
  | imm >= 0 && imm < 4096 =
      ( 0x71000000 .|. (fromIntegral imm `shiftL` 10) .|. (fromIntegral rn `shiftL` 5) .|. fromIntegral rd
      , "subs " ++ regW rd ++ ", " ++ regW rn ++ ", #" ++ show imm
      )
  | otherwise = error "Mhs.Compile.subsImm32: out of range"

cmpReg :: Reg -> Reg -> AsmInsn
cmpReg rn rm =
  ( 0xEB00001F .|. (fromIntegral rm `shiftL` 16) .|. (fromIntegral rn `shiftL` 5)
  , "cmp " ++ regX rn ++ ", " ++ regX rm
  )

ldrOff :: Reg -> Reg -> Int -> AsmInsn
ldrOff rt rn off
  | off >= 0 && off `mod` 8 == 0 && off <= 32760 =
      ( 0xF9400000 .|. (fromIntegral (off `div` 8) `shiftL` 10) .|. (fromIntegral rn `shiftL` 5) .|. fromIntegral rt
      , "ldr " ++ regX rt ++ ", [" ++ regX rn ++ if off == 0 then "]" else ", #" ++ show off ++ "]"
      )
  | otherwise = error ("Mhs.Compile.ldrOff: out of range " ++ show off)

-- Load with an unscaled, possibly negative, offset.
ldurOff :: Reg -> Reg -> Int -> AsmInsn
ldurOff rt rn off
  | off >= -256 && off < 256 =
      ( 0xF8400000 .|. ((fromIntegral off .&. 0x1FF) `shiftL` 12) .|. (fromIntegral rn `shiftL` 5) .|. fromIntegral rt
      , "ldur " ++ regX rt ++ ", [" ++ regX rn ++ ", #" ++ show off ++ "]"
      )
  | otherwise = error ("Mhs.Compile.ldurOff: out of range " ++ show off)

strOff :: Reg -> Reg -> Int -> AsmInsn
strOff rt rn off
  | off >= 0 && off `mod` 8 == 0 && off <= 32760 =
      ( 0xF9000000 .|. (fromIntegral (off `div` 8) `shiftL` 10) .|. (fromIntegral rn `shiftL` 5) .|. fromIntegral rt
      , "str " ++ regX rt ++ ", [" ++ regX rn ++ if off == 0 then "]" else ", #" ++ show off ++ "]"
      )
  | otherwise = error ("Mhs.Compile.strOff: out of range " ++ show off)

pushReg :: Reg -> AsmInsn
pushReg rt =
  ( 0xF81F8C00 .|. (fromIntegral rStackPtr `shiftL` 5) .|. fromIntegral rt
  , "str " ++ regX rt ++ ", [" ++ regX rStackPtr ++ ", #-8]!"
  )

popReg :: Reg -> AsmInsn
popReg rt =
  ( 0xF8408400 .|. (fromIntegral rStackPtr `shiftL` 5) .|. fromIntegral rt
  , "ldr " ++ regX rt ++ ", [" ++ regX rStackPtr ++ "], #8"
  )

popPair :: Reg -> Reg -> AsmInsn
popPair rt1 rt2 =
  ( 0xA8C10000 .|. (fromIntegral rt2 `shiftL` 10) .|. (fromIntegral rStackPtr `shiftL` 5) .|. fromIntegral rt1
  , "ldp " ++ regX rt1 ++ ", " ++ regX rt2 ++ ", [" ++ regX rStackPtr ++ "], #16"
  )

stpLR :: AsmInsn
stpLR = (0xA9BF7FE0 .|. fromIntegral rLR, "stp x30, xzr, [sp, #-16]!")

ldpLR :: AsmInsn
ldpLR = (0xA8C17FE0 .|. fromIntegral rLR, "ldp x30, xzr, [sp], #16")

stpCS :: Reg -> AsmInsn
stpCS rt = (0xA9BF7FE0 .|. fromIntegral rt, "stp " ++ regX rt ++ ", xzr, [sp, #-16]!")

ldpCS :: Reg -> AsmInsn
ldpCS rt = (0xA8C17FE0 .|. fromIntegral rt, "ldp " ++ regX rt ++ ", xzr, [sp], #16")

ubfxW :: Reg -> Reg -> Int -> Int -> AsmInsn
ubfxW rd rn lsb width =
  ( 0x53000000 .|. (fromIntegral lsb `shiftL` 16) .|. (fromIntegral (lsb + width - 1) `shiftL` 10) .|. (fromIntegral rn `shiftL` 5) .|. fromIntegral rd
  , "ubfx " ++ regW rd ++ ", " ++ regW rn ++ ", #" ++ show lsb ++ ", #" ++ show width
  )

lsrW :: Reg -> Reg -> Int -> AsmInsn
lsrW rd rn sh =
  ( 0x53007C00 .|. (fromIntegral sh `shiftL` 16) .|. (fromIntegral rn `shiftL` 5) .|. fromIntegral rd
  , "lsr " ++ regW rd ++ ", " ++ regW rn ++ ", #" ++ show sh
  )

brReg :: Reg -> AsmInsn
brReg rn =
  ( 0xD61F0000 .|. (fromIntegral rn `shiftL` 5)
  , "br " ++ regX rn
  )

blrReg :: Reg -> AsmInsn
blrReg rn =
  ( 0xD63F0000 .|. (fromIntegral rn `shiftL` 5)
  , "blr " ++ regX rn
  )

bRel :: Int -> Word32
bRel off = 0x14000000 .|. (fromIntegral off .&. 0x03FFFFFF)

bCondRel :: Word32 -> Int -> Word32
bCondRel cond off = 0x54000000 .|. ((fromIntegral off .&. 0x7FFFF) `shiftL` 5) .|. cond

condEQ, condNE, condHS, condLO, condMI, condHI, condLS, condGE, condLT, condGT, condLE :: Word32
condEQ = 0
condNE = 1
condHS = 2
condLO = 3
condMI = 4
condHI = 8
condLS = 9
condGE = 10
condLT = 11
condGT = 12
condLE = 13

condName :: Word32 -> String
condName c
  | c == condEQ = "eq"
  | c == condNE = "ne"
  | c == condHS = "hs"
  | c == condLO = "lo"
  | c == condMI = "mi"
  | c == condHI = "hi"
  | c == condLS = "ls"
  | c == condGE = "ge"
  | c == condLT = "lt"
  | c == condGT = "gt"
  | c == condLE = "le"
  | otherwise   = show c

-----------------------------------------------------------------------------
-- Tiny assembler with integer labels

data AsmItem
  = Insn AsmInsn
  | LoadImm Reg Word64 String   -- load a constant (with a comment), see movImm and inPool
  | Label Int
  | BLabel Int
  | BCondLabel Word32 Int
  | Note String

data DisasmLine
  = DLabel Int
  | DInsn Int Word32 String

-- Assemble to machine code and its disassembly.
-- The machine code is taken from the disassembly, so they always agree;
-- the disassembly text is lazy, so it costs nothing unless it is printed.
-- The literal pool follows the code, 8 byte aligned (the code starts on a page);
-- it has each constant that goes there once.
assemble :: [AsmItem] -> ([Word32], [DisasmLine])
assemble items = (words32, disasm)
  where
    (total, labels, offs) = pass1 0 [] items
    pass1 pc ls [] = (pc, ls, [])
    pass1 pc ls (it : its) =
      let (sz, ls') = case it of
            Insn _         -> (1, ls)
            LoadImm _ w _  -> (if inPool w then 1 else length (movImm rX0 w), ls)
            Label l        -> (0, (l, pc) : ls)
            BLabel _       -> (1, ls)
            BCondLabel _ _ -> (1, ls)
            Note _         -> (0, ls)
          (t, ls'', rest) = pass1 (pc + sz) ls' its
      in (t, ls'', pc : rest)

    pool = nub [ w | LoadImm _ w _ <- items, inPool w ]
    poolStart = total + total `mod` 2
    poolAddr w = case elemIndex w pool of
      Just i  -> poolStart + 2 * i
      Nothing -> error "Mhs.Compile.assemble: not in the pool"
    poolComment w = comment (head ([ nm | LoadImm _ w' nm <- items, w' == w, not (null nm) ] ++ [""]))
    comment nm = if null nm then "" else " ; " ++ nm
    poolLines =
      [ DInsn (total * 4) 0 ".word 0 (pool alignment)" | odd total ] ++
      concat [ [ DInsn (a * 4) (fromIntegral w) (".quad 0x" ++ showHex w "" ++ poolComment w)
               , DInsn (a * 4 + 4) (fromIntegral (w `shiftR` 32)) "" ]
             | w <- pool, let a = poolAddr w ]

    findLabel l = case lookup l labels of
      Just pc -> pc
      Nothing -> error ("Mhs.Compile.assemble: missing label " ++ show l)

    resolve (pc, it) = case it of
      Insn (w, s)     -> [DInsn (pc * 4) w s]
      LoadImm r w nm
        | inPool w    -> [DInsn (pc * 4) (ldrLit r (poolAddr w - pc)) ("ldr " ++ regX r ++ ", =0x" ++ showHex w "" ++ comment nm)]
        | otherwise   ->
            let ins = movImm r w
                ann k (iw, s) = DInsn ((pc + k) * 4) iw (if k == length ins - 1 then s ++ comment nm else s)
            in  zipWith ann [0 ..] ins
      Label l         -> [DLabel l]
      BLabel l        -> [DInsn (pc * 4) (bRel (findLabel l - pc)) ("b L" ++ show l)]
      BCondLabel c l  -> [DInsn (pc * 4) (bCondRel c (findLabel l - pc)) ("b." ++ condName c ++ " L" ++ show l)]
      Note _          -> []

    disasm  = concatMap resolve (zip offs items) ++ poolLines
    words32 = [ w | DInsn _ w _ <- disasm ]

ppLittleAsm :: [AsmItem] -> String
ppLittleAsm = unlines . concatMap pp
  where
    pp (Note s)         = ["  " ++ s]
    pp (Label l)        = ["L" ++ show l ++ ":"]
    pp (BLabel l)       = ["  JUMP L" ++ show l]
    pp (BCondLabel c l) = ["  BRANCH_" ++ condName c ++ " L" ++ show l]
    pp (Insn _)         = []
    pp (LoadImm _ _ _)  = []

ppDisasm :: [DisasmLine] -> String
ppDisasm = unlines . map pp
  where
    pad n s = replicate (n - length s) '0' ++ s
    hex8 w  = pad 8 (showHex w "")
    hex4 o  = pad 4 (showHex o "")
    pp (DLabel l)       = "L" ++ show l ++ ":"
    pp (DInsn o w mnem) = "  " ++ hex4 o ++ ": " ++ hex8 w ++ "    " ++ mnem

-- Call, or jump to, a runtime helper, with its address in x2.
callAbs, jumpAbs :: String -> Ptr () -> [AsmItem]
callAbs nm p = [LoadImm rX2 (ptrWord p) nm, Insn (blrReg rX2)]
jumpAbs nm p = [Note ("TAIL_JUMP " ++ nm), LoadImm rX2 (ptrWord p) nm, Insn (brReg rX2)]

ptrWord :: Ptr () -> Word64
ptrWord p = fromIntegral (ptrToWordPtr p)

-----------------------------------------------------------------------------
-- Compiler state

type Env  = [(String, EnvEntry)]
type Tags = [(String, Int)]      -- the tag of each primitive

-- What compiling needs, besides the code.
data Ctx = Ctx
  { cxDiag    :: Bool            -- print the code
  , cxHelpers :: JitHelpers
  , cxTags    :: Tags
  }

type LabelId = Int

data EnvEntry
  = Param Int Bool      -- parameter index 0..arity-1, True if known evaluated
  | Slot Int Bool       -- Case AP slot 1..depth-1, True if known evaluated
  | DirectSlot Int Bool -- direct NODEPTR slot 0..depth-1 (self or Let1), True if known evaluated
  | RefVal AnyType      -- compiled top-level def from Prog defs

data CGState = CGState
  { cgNextLbl   :: Int
  , cgRefs      :: [AnyType]
  , cgNRefs     :: Int
  , cgCode      :: [AsmItem]
  , cgStubs     :: [AsmItem]
  , cgSelfSlot  :: Int
  , cgMaxPush   :: Int        -- most words pushed below the stack pointer at entry
  , cgDepthBase :: Int        -- words below the entry stack pointer = depth + cgDepthBase
  , cgHelpers   :: JitHelpers
  , cgTags      :: Tags
  }

newtype CG a = CG (CGState -> (a, CGState))

instance Functor CG where
  fmap f (CG g) = CG $ \ s -> let (a, s') = g s in (f a, s')

instance Applicative CG where
  pure a = CG $ \ s -> (a, s)
  CG mf <*> CG mx = CG $ \ s ->
    let (f, s1) = mf s
        (x, s2) = mx s1
    in (f x, s2)

instance Monad CG where
  CG ma >>= k = CG $ \ s ->
    let (a, s1) = ma s
        CG mb = k a
    in mb s1

freshLbl :: CG LabelId
freshLbl = CG $ \ s -> (cgNextLbl s, s { cgNextLbl = cgNextLbl s + 1 })

emit :: AsmItem -> CG ()
emit it = CG $ \ s -> ((), s { cgCode = it : cgCode s })

emitMany :: [AsmItem] -> CG ()
emitMany its = CG $ \ s -> ((), s { cgCode = reverse its ++ cgCode s })

emitInsns :: [AsmInsn] -> CG ()
emitInsns ws = emitMany (map Insn ws)

emitStubs :: [AsmItem] -> CG ()
emitStubs its = CG $ \ s -> ((), s { cgStubs = reverse its ++ cgStubs s })

-- Record that the stack holds depth slots (in the depth numbering of the code generator).
-- The function prologue checks that there is room for the deepest one.
noteDepth :: Int -> CG ()
noteDepth depth = CG $ \ s -> ((), s { cgMaxPush = max (cgMaxPush s) (depth + cgDepthBase s) })

getHelpers :: CG JitHelpers
getHelpers = CG $ \ s -> (cgHelpers s, s)

-- The tag of a primitive.
getPrimTag :: String -> CG Int
getPrimTag name = CG $ \ s ->
  case lookup name (cgTags s) of
    Just t  -> (t, s)
    Nothing -> error ("Mhs.Compile: unknown primop " ++ name)

emitCall, emitJump :: String -> (JitHelpers -> Ptr ()) -> CG ()
emitCall nm helper = getHelpers >>= emitMany . callAbs nm . helper
emitJump nm helper = getHelpers >>= emitMany . jumpAbs nm . helper

addRef :: AnyType -> CG Int
addRef v = CG $ \ s ->
  let idx = cgNRefs s
  in (idx, s { cgRefs = v : cgRefs s, cgNRefs = idx + 1 })

-----------------------------------------------------------------------------
-- Combinator-style compilation

peelLams :: Exp -> ([String], Exp)
peelLams (Lam v b) = let (vs, b') = peelLams b in (v : vs, b')
peelLams e         = ([], e)

peelApps :: Exp -> (Exp, [Exp])
peelApps = go []
  where
    go as (App f a) = go (a : as) f
    go as e         = (e, as)

getSelfSlot :: CG Int
getSelfSlot = CG $ \ s -> (cgSelfSlot s, s)

emitLoadRefTo :: Reg -> String -> Int -> Int -> CG ()
emitLoadRefTo reg desc depth idx = do
  selfSlot <- getSelfSlot
  emit (Note ("LOAD_REF " ++ regX reg ++ " <- #" ++ show idx ++ " (" ++ desc ++ ")"))
  emitInsns
    [ ldrOff reg rStackPtr ((depth - 1 - selfSlot) * 8)
    , ldrOff reg reg 8                       -- struct jit_desc *
    , ldrOff reg reg (jitDescRefs info + idx * 8)   -- jd_refs[idx]
    ]

emitLoadRef :: String -> Int -> Int -> CG ()
emitLoadRef desc depth idx = do
  emitLoadRefTo rX8 desc depth idx
  emitInsns [pushReg rX8]

emitAlloc1 :: CG ()
emitAlloc1 = do
  jh <- getHelpers
  lSlow <- freshLbl
  lBack <- freshLbl
  emitMany
    [ Insn (cmpReg rBumpPtr rBumpEnd)
    , BCondLabel condEQ lSlow
    , Insn (movReg rX1 rBumpPtr)
    , Insn (addImm rBumpPtr rBumpPtr 16)
    , Label lBack
    ]
  emitStubs $
    [ Label lSlow
    , Note "STUB_ALLOC1_SLOW"
    , Insn stpLR
    ] ++ callAbs "L_alloc1_slow" (jhAlloc1Slow jh) ++
    [ Insn ldpLR
    , BLabel lBack
    ]

-- Put the unboxed value in x0, of type t, in a new value node, and push it.
emitBoxX0 :: UTy -> CG ()
emitBoxX0 t = do
  emit (Note ("BOX_D" ++ uTyName t))
  emitInsns [stpCS rX0]
  emitAlloc1
  emitInsns [ldpCS rX0]
  emitMany (storeUnboxed t rX1 0)
  emitInsns [pushReg rX1]

loadVarTo :: Reg -> Int -> Env -> String -> CG ()
loadVarTo reg depth env v = case lookup v env of
  Just (DirectSlot s _) -> do
    emit (Note ("LOAD_DIRECT " ++ regX reg ++ " <- " ++ v))
    emitInsns [ldrOff reg rStackPtr ((depth - 1 - s) * 8)]
  Just (Slot s _) -> do
    emit (Note ("LOAD_SLOT " ++ regX reg ++ " <- " ++ v))
    emitInsns
      [ ldrOff reg rStackPtr ((depth - 1 - s) * 8)
      , ldrOff reg reg 8
      ]
  Just (Param i _) -> do
    emit (Note ("LOAD_ARG " ++ regX reg ++ " <- " ++ v ++ " (param " ++ show i ++ ")"))
    emitInsns
      [ ldrOff reg rStackPtr ((depth + i) * 8)
      , ldrOff reg reg 8
      ]
  Just (RefVal val) ->
    addRef val >>= emitLoadRefTo reg v depth
  Nothing -> error ("Mhs.Compile: unbound variable " ++ v)

compileVar :: Int -> Env -> String -> CG ()
compileVar depth env v = do
  loadVarTo rX8 depth env v
  emitInsns [pushReg rX8]

loadLeafTo :: Reg -> Int -> Env -> Exp -> CG ()
loadLeafTo reg depth env expr = case expr of
  Var v -> loadVarTo reg depth env v
  Con k n -> do
    emit (Note ("LOAD_CON " ++ regX reg ++ " <- C_" ++ show k ++ "_" ++ show n))
    let w = fromIntegral (encodeNodePtr (Comb (C k n)))
    emit (LoadImm reg w "")
  Lit (LPrim name) -> do
    t <- getPrimTag name
    emit (Note ("LOAD_PRIM " ++ regX reg ++ " <- " ++ name ++ " (tag " ++ show t ++ ")"))
    let w = fromIntegral (encodeNodePtr (Comb (Prim t)))
    emit (LoadImm reg w "")
  Lit (LInt n)     -> addRef (unsafeCoerce n) >>= emitLoadRefTo reg (show n) depth
  Lit (LString s)  -> addRef (unsafeCoerce s) >>= emitLoadRefTo reg (show s) depth
  Lit (LBytes b)   -> addRef (unsafeCoerce b) >>= emitLoadRefTo reg "bytes" depth
  Lit (LDouble d)  -> addRef (unsafeCoerce d) >>= emitLoadRefTo reg (show d) depth
  Lit (LFloat f)   -> addRef (unsafeCoerce f) >>= emitLoadRefTo reg (show f) depth
  Lit (LInt64 i)   -> addRef (unsafeCoerce i) >>= emitLoadRefTo reg (show i) depth
  Lit (LInteger i) -> addRef (unsafeCoerce i) >>= emitLoadRefTo reg (show i) depth
  _ -> error ("Mhs.Compile: unsupported expression in non-tail position: " ++ show expr)

-----------------------------------------------------------------------------
-- Unboxed values

-- The types of unboxed values.  An unboxed value is kept in an X register:
-- an Int or an Int64 as it is, a Double as its bits, and a Float as its bits
-- in the low half.  The upper half of a Float is undefined, as it is in a
-- Float value node made by the runtime, which only sets the low half.
-- A Word or a Char is like an Int, and uses the same primitives, except for
-- the unsigned ones; a Word64 is like an Int64.
-- An Int64 is computed like an Int, but its value node has its own tag.
data UTy = UInt | UInt64 | UDouble | UFloat
  deriving (Eq)

isIntTy :: UTy -> Bool
isIntTy t = t == UInt || t == UInt64

-- For the notes.
uTyName :: UTy -> String
uTyName UInt    = "INT"
uTyName UInt64  = "INT64"
uTyName UDouble = "DBL"
uTyName UFloat  = "FLT"

-- The tag word of a value node of the type.
valueTag :: UTy -> Word64
valueTag t = fromIntegral (encodeNodePtr (ValueTag (d info)))
  where d = case t of
              UInt    -> dInt
              UInt64  -> dInt64
              UDouble -> dDbl
              UFloat  -> dFlt32

-- Store the unboxed value in x0, of type t, as a value node at off(rb).
-- An Int has its tag in a register, the others use x10.
storeUnboxed :: UTy -> Reg -> Int -> [AsmItem]
storeUnboxed t rb off =
  tagStore ++ [Insn (strOff rX0 rb (off + 8))]
  where
    tagStore = case t of
      UInt -> [Insn (strOff rDintTag rb off)]
      _    -> [LoadImm rX10 (valueTag t) ("D_" ++ uTyName t), Insn (strOff rX10 rb off)]

-- The type and the unboxed value of a literal.
unboxedLit :: Literal -> Maybe (UTy, Word64)
unboxedLit (LInt n)    = Just (UInt, fromIntegral n)
unboxedLit (LInt64 n)  = Just (UInt64, fromIntegral n)
unboxedLit (LDouble d) = Just (UDouble, castDoubleToWord64 d)
unboxedLit (LFloat f)  = Just (UFloat, fromIntegral (castFloatToWord32 f))
unboxedLit _           = Nothing

showUnboxedLit :: Literal -> String
showUnboxedLit (LInt n)    = show n
showUnboxedLit (LInt64 n)  = show n
showUnboxedLit (LDouble d) = show d
showUnboxedLit (LFloat f)  = show f
showUnboxedLit l           = show l

-- A binary arithmetic primitive: the type of the operands and the result,
-- and the code for x0 := x8 op x0.
-- These cannot fail, so they can be computed before they are needed.
arith2 :: String -> Maybe (UTy, [AsmInsn])
arith2 op = case op of
  "+"     -> int UInt addReg
  "u+"    -> int UInt addReg
  "-"     -> int UInt subReg
  "u-"    -> int UInt subReg
  "*"     -> int UInt mulReg
  "u*"    -> int UInt mulReg
  "and"   -> int UInt andReg
  "or"    -> int UInt orReg
  "xor"   -> int UInt xorReg
  "shl"   -> int UInt lslReg
  "shr"   -> int UInt lsrReg
  "ashr"  -> int UInt asrReg
  "I+"    -> int UInt64 addReg
  "Iu+"   -> int UInt64 addReg
  "I-"    -> int UInt64 subReg
  "Iu-"   -> int UInt64 subReg
  "I*"    -> int UInt64 mulReg
  "Iu*"   -> int UInt64 mulReg
  "Iand"  -> int UInt64 andReg
  "Ior"   -> int UInt64 orReg
  "Ixor"  -> int UInt64 xorReg
  "Ishl"  -> int UInt64 lslReg    -- the shift count is an Int
  "Ishr"  -> int UInt64 lsrReg
  "Iashr" -> int UInt64 asrReg
  "d+"    -> fp UDouble faddF
  "d-"    -> fp UDouble fsubF
  "d*"    -> fp UDouble fmulF
  "d/"    -> fp UDouble fdivF
  "f+"    -> fp UFloat faddF
  "f-"    -> fp UFloat fsubF
  "f*"    -> fp UFloat fmulF
  "f/"    -> fp UFloat fdivF
  _       -> Nothing
  where
    int t f = Just (t, [f rX0 rX8 rX0])
    fp t f  = Just (t, [fmovToFP t 0 rX8, fmovToFP t 1 rX0, f t 0 0 1, fmovFromFP t rX0 0])

-- Division, which can fail: quot and rem raise an exception when dividing by
-- 0, and the signed quot also when the result overflows (minBound by -1).
-- So they are only computed when the value is needed (see isStrictSafe).
data DivOp = SQuot | SRem | UQuot | URem

divOp :: String -> Maybe (UTy, DivOp)
divOp op = case op of
  "quot"   -> Just (UInt, SQuot)
  "rem"    -> Just (UInt, SRem)
  "uquot"  -> Just (UInt, UQuot)
  "urem"   -> Just (UInt, URem)
  "Iquot"  -> Just (UInt64, SQuot)
  "Irem"   -> Just (UInt64, SRem)
  "Iuquot" -> Just (UInt64, UQuot)
  "Iurem"  -> Just (UInt64, URem)
  _        -> Nothing

-- x0 := x8 `op` x0, or raise an exception.
-- The rem by -1 needs no test: sdiv gives -x8 (minBound for minBound),
-- so the msub gives 0, as the runtime does.
emitDiv :: DivOp -> CG ()
emitDiv op = do
  lDiv0 <- freshLbl
  emitMany [Insn (cmpImm64 rX0 0), BCondLabel condEQ lDiv0]
  emitRaiseStub lDiv0 "DIVIDE_BY_ZERO" "L_evala_raise_div0" jhRaiseDiv0
  case op of
    SQuot -> do
      lOvf <- freshLbl
      lDiv <- freshLbl
      emitMany
        [ Insn (cmnImm64 rX0 1)
        , BCondLabel condNE lDiv
        , LoadImm rX9 0x8000000000000000 "minBound"
        , Insn (cmpReg rX8 rX9)
        , BCondLabel condEQ lOvf
        , Label lDiv
        , Insn (sdivReg rX0 rX8 rX0)
        ]
      emitRaiseStub lOvf "OVERFLOW" "L_evala_raise_ovf" jhRaiseOvf
    SRem  -> emitInsns [sdivReg rX9 rX8 rX0, msubReg rX0 rX9 rX0 rX8]
    UQuot -> emitInsns [udivReg rX0 rX8 rX0]
    URem  -> emitInsns [udivReg rX9 rX8 rX0, msubReg rX0 rX9 rX0 rX8]

-- A cold stub at the label that raises an exception.
emitRaiseStub :: LabelId -> String -> String -> (JitHelpers -> Ptr ()) -> CG ()
emitRaiseStub lbl note nm helper = do
  jh <- getHelpers
  emitStubs ([Label lbl, Note note] ++ jumpAbs nm (helper jh))

-- All the binary arithmetic primitives: the type, and the code for
-- x0 := x8 op x0.
arithOp2 :: String -> Maybe (UTy, CG ())
arithOp2 op
  | Just (t, code) <- arith2 op = Just (t, emitInsns code)
  | Just (t, d) <- divOp op     = Just (t, emitDiv d)
  | otherwise                   = Nothing

-- A unary arithmetic primitive or a conversion: the type of the result, and
-- the code for x0 := op x0.  (The code for the operand does not depend on
-- its type.)  The conversions do what the C casts in the runtime do;
-- e.g., fcvtzs, which is what (value_t) on a double compiles to.
arith1 :: String -> Maybe (UTy, [AsmInsn])
arith1 op = case op of
  "neg"     -> int UInt negReg
  "uneg"    -> int UInt negReg
  "inv"     -> int UInt mvnReg
  "Ineg"    -> int UInt64 negReg
  "Iuneg"   -> int UInt64 negReg
  "Iinv"    -> int UInt64 mvnReg
  "dneg"    -> fp UDouble
  "fneg"    -> fp UFloat
  "itod"    -> fromInt True UDouble
  "utod"    -> fromInt False UDouble
  "Itod"    -> fromInt True UDouble
  "itof"    -> fromInt True UFloat
  "utof"    -> fromInt False UFloat
  "Itof"    -> fromInt True UFloat
  "dtoi"    -> toInt UDouble
  "ftoi"    -> toInt UFloat
  "dtof"    -> fpToFp UDouble UFloat
  "ftod"    -> fpToFp UFloat UDouble
  "itoI"    -> Just (UInt64, [])   -- the same bits, as another type
  "utoU"    -> Just (UInt64, [])
  "Itoi"    -> Just (UInt, [])
  "Utou"    -> Just (UInt, [])
  "toDbl"   -> Just (UDouble, [])  -- the raw bit casts
  "fromDbl" -> Just (UInt64, [])
  "toFlt"   -> Just (UFloat, [])
  "fromFlt" -> Just (UInt, [movRegW rX0 rX0])  -- the upper half of a Float is undefined
  _         -> Nothing
  where
    int t f = Just (t, [f rX0 rX0])
    fp t  = Just (t, [fmovToFP t 0 rX0, fnegF t 0 0, fmovFromFP t rX0 0])
    fromInt signed t = Just (t, [cvtfF signed t 0 rX0, fmovFromFP t rX0 0])
    toInt t = Just (UInt, [fmovToFP t 0 rX0, fcvtzsF t rX0 0])
    fpToFp f t = Just (t, [fmovToFP f 0 rX0, fcvtF t 0 0, fmovFromFP t rX0 0])

-- A comparison primitive: the type of the operands, and the condition that
-- holds after comparing them with compareRegs.
-- After an fcmp, eq, mi, ls, gt, and ge are false when an operand is a NaN,
-- and ne is true, as for the C comparisons in the runtime.  (lt and le are
-- true for a NaN, so < and <= use mi and ls.)
compareOp :: String -> Maybe (UTy, Word32)
compareOp op = case op of
  "<"    -> Just (UInt, condLT)
  "<="   -> Just (UInt, condLE)
  ">"    -> Just (UInt, condGT)
  ">="   -> Just (UInt, condGE)
  "=="   -> Just (UInt, condEQ)
  "/="   -> Just (UInt, condNE)
  "u<"   -> Just (UInt, condLO)
  "u<="  -> Just (UInt, condLS)
  "u>"   -> Just (UInt, condHI)
  "u>="  -> Just (UInt, condHS)
  "I<"   -> Just (UInt64, condLT)
  "I<="  -> Just (UInt64, condLE)
  "I>"   -> Just (UInt64, condGT)
  "I>="  -> Just (UInt64, condGE)
  "I=="  -> Just (UInt64, condEQ)
  "I/="  -> Just (UInt64, condNE)
  "Iu<"  -> Just (UInt64, condLO)
  "Iu<=" -> Just (UInt64, condLS)
  "Iu>"  -> Just (UInt64, condHI)
  "Iu>=" -> Just (UInt64, condHS)
  "d<"   -> Just (UDouble, condMI)
  "d<="  -> Just (UDouble, condLS)
  "d>"   -> Just (UDouble, condGT)
  "d>="  -> Just (UDouble, condGE)
  "d=="  -> Just (UDouble, condEQ)
  "d/="  -> Just (UDouble, condNE)
  "f<"   -> Just (UFloat, condMI)
  "f<="  -> Just (UFloat, condLS)
  "f>"   -> Just (UFloat, condGT)
  "f>="  -> Just (UFloat, condGE)
  "f=="  -> Just (UFloat, condEQ)
  "f/="  -> Just (UFloat, condNE)
  _      -> Nothing

-- Compare the unboxed values in two registers.
compareRegs :: UTy -> Reg -> Reg -> [AsmInsn]
compareRegs t rn rm
  | isIntTy t = [cmpReg rn rm]
  | otherwise = [fmovToFP t 0 rn, fmovToFP t 1 rm, fcmpF t 0 1]

-- The type of an expression that evalToUnboxed computes itself,
-- i.e., a literal or arithmetic.
unboxedTy :: Exp -> Maybe UTy
unboxedTy (Lit l)                          = fst <$> unboxedLit l
unboxedTy (App (App (Lit (LPrim op)) _) _) = fst <$> arithOp2 op
unboxedTy (App (Lit (LPrim op)) _)         = fst <$> arith1 op
unboxedTy _                                = Nothing

-- True if the unboxed value of the expression can be computed without
-- evaluating anything: it is a literal, an evaluated variable, or arithmetic
-- on such.  Not division, which can fail, and so must not be computed before
-- it is needed.
isStrictSafe :: Env -> Exp -> Bool
isStrictSafe _   (Lit l) = isJust (unboxedLit l)
isStrictSafe env (Var v) = case lookup v env of
  Just (Param _ ev)      -> ev
  Just (Slot _ ev)       -> ev
  Just (DirectSlot _ ev) -> ev
  _                      -> False
isStrictSafe env (App (App (Lit (LPrim op)) a) b)
  | isJust (arith2 op) = isStrictSafe env a && isStrictSafe env b
isStrictSafe env (App (Lit (LPrim op)) a)
  | isJust (arith1 op) = isStrictSafe env a
isStrictSafe _ _ = False

-- Arithmetic that can be computed now, and stored as a value node instead of
-- building its application.
isBoxedSafeArith :: Env -> Exp -> Bool
isBoxedSafeArith env (App (App (Lit (LPrim op)) a) b) =
  isJust (arith2 op) && isStrictSafe env a && isStrictSafe env b
isBoxedSafeArith env (App (Lit (LPrim op)) a) =
  isJust (arith1 op) && isStrictSafe env a
isBoxedSafeArith _ _ = False

markEvaluated :: String -> Env -> Env
markEvaluated v = map upd
  where
    upd (k, Param i _)      | k == v = (k, Param i True)
    upd (k, Slot s _)       | k == v = (k, Slot s True)
    upd (k, DirectSlot s _) | k == v = (k, DirectSlot s True)
    upd kv                           = kv

-- Conservative bottom-up strictness check: True if evaluating the expression
-- to WHNF is guaranteed to evaluate @x@ to WHNF on every execution path.
isStrictIn :: String -> Exp -> Bool
isStrictIn x = go
  where
    go (Var v) = v == x
    go (App (App (Lit (LPrim "seq")) a) b) = go a || go b
    go (App (App (Lit (LPrim op)) a) b)
      | isJust (arithOp2 op) || isJust (compareOp op) = go a || go b
    go (App (Lit (LPrim op)) a)
      | isJust (arith1 op) = go a
    go (App f _) = go f
    go (Case scrut arms mdef) =
      go scrut ||
      ((not (null arms) || isJust mdef) &&
       all (\ (PCon _ _ pvs, rhs) -> x `notElem` pvs && go rhs) arms &&
       maybe True go mdef)
    go (Let1 v rhs body) =
      (x /= v && go body) || (go rhs && isStrictIn v body)
    go (Let bs body) =
      x `notElem` map fst bs && go body
    go _ = False

evalSeqArg :: Int -> Int -> Env -> Exp -> CG Env
evalSeqArg arity depth env x = case x of
  Lit l | isJust (unboxedLit l) -> return env
  Lit (LPrim _) -> return env
  Var v | Just (Param _ True) <- lookup v env -> return env
        | Just (Slot _ True) <- lookup v env -> return env
        | Just (DirectSlot _ True) <- lookup v env -> return env
        | Just (DirectSlot s False) <- lookup v env -> do
            -- Evaluate the variable and update its slot with the value.
            -- For a constructor with fields, or a PAP, L_evala returns just the head in x0
            -- and leaves the spine on the stack; then the value is the outermost cell
            -- of the spine, i.e., the cell just below the stack pointer before the call.
            emit (Note ("SEQ_DIRECT " ++ v))
            lNoSpine <- freshLbl
            emitInsns [ldrOff rX0 rStackPtr ((depth - 1 - s) * 8)]
            emitInsns [stpCS rStackPtr]
            emitCall "L_evala" jhEvala
            emitInsns [ldpCS rX9]
            emitMany
              [ Insn (cmpReg rStackPtr rX9)
              , BCondLabel condEQ lNoSpine
              , Insn (ldurOff rX0 rX9 (-8))
              , Label lNoSpine
              , Insn (movReg rStackPtr rX9)
              , Insn (strOff rX0 rStackPtr ((depth - 1 - s) * 8))
              ]
            return (markEvaluated v env)
  _ -> do
    emit (Note "SEQ_ARG")
    compileToX0 arity depth env x
    emitInsns [stpCS rStackPtr]
    emitCall "L_evala" jhEvala
    emitInsns [ldpCS rStackPtr]
    return env

-- Evaluate an expression to its unboxed value in x0, see UTy, and return env
-- updated with the variables that became known to be evaluated.
-- The value of a variable is the payload of its value node, whatever its type.
evalToUnboxed :: Int -> Int -> Env -> Exp -> CG Env
evalToUnboxed arity depth env expr = case expr of
  App (App (Lit (LPrim "seq")) x) y -> do
    env1 <- evalSeqArg arity depth env x
    evalToUnboxed arity depth env1 y
  Lit l | Just (t, w) <- unboxedLit l -> do
    emit (Note (uTyName t ++ "_IMM " ++ showUnboxedLit l))
    emit (LoadImm rX0 w "")
    return env
  Var v -> case lookup v env of
    Just (Param i True) -> do
      emit (Note ("UNBOX_EVALED_ARG " ++ v))
      emitInsns
        [ ldrOff rX0 rStackPtr ((depth + i) * 8)
        , ldrOff rX0 rX0 8
        , ldrOff rX0 rX0 8
        ]
      return env
    Just (Param i False) -> do
      emit (Note ("EVAL_UNBOX_ARG " ++ v))
      emitInsns
        [ ldrOff rX0 rStackPtr ((depth + i) * 8)
        , ldrOff rX0 rX0 8
        ]
      emitCall "L_evala" jhEvala
      emitInsns
        [ ldrOff rX9 rStackPtr ((depth + i) * 8)
        , strOff rX0 rX9 8
        , ldrOff rX0 rX0 8
        ]
      return (markEvaluated v env)
    Just (Slot s True) -> do
      emit (Note ("UNBOX_EVALED_SLOT " ++ v))
      emitInsns
        [ ldrOff rX0 rStackPtr ((depth - 1 - s) * 8)
        , ldrOff rX0 rX0 8
        , ldrOff rX0 rX0 8
        ]
      return env
    Just (Slot s False) -> do
      emit (Note ("EVAL_UNBOX_SLOT " ++ v))
      emitInsns
        [ ldrOff rX0 rStackPtr ((depth - 1 - s) * 8)
        , ldrOff rX0 rX0 8
        ]
      emitCall "L_evala" jhEvala
      emitInsns
        [ ldrOff rX9 rStackPtr ((depth - 1 - s) * 8)
        , strOff rX0 rX9 8
        , ldrOff rX0 rX0 8
        ]
      return (markEvaluated v env)
    Just (DirectSlot s True) -> do
      emit (Note ("UNBOX_EVALED_DIRECT " ++ v))
      emitInsns
        [ ldrOff rX0 rStackPtr ((depth - 1 - s) * 8)
        , ldrOff rX0 rX0 8
        ]
      return env
    Just (DirectSlot s False) -> do
      emit (Note ("EVAL_UNBOX_DIRECT " ++ v))
      emitInsns [ldrOff rX0 rStackPtr ((depth - 1 - s) * 8)]
      emitCall "L_evala" jhEvala
      emitInsns
        [ strOff rX0 rStackPtr ((depth - 1 - s) * 8)
        , ldrOff rX0 rX0 8
        ]
      return (markEvaluated v env)
    _ -> do
      compileToX0 arity depth env expr
      emitCall "L_evala" jhEvala
      emitInsns [ldrOff rX0 rX0 8]
      return env
  App (App (Lit (LPrim op)) a) b | Just (t, code) <- arithOp2 op -> do
    env1 <- evalToUnboxed arity depth env a
    emitInsns [stpCS rX0]
    env2 <- evalToUnboxed arity depth env1 b
    emitInsns [ldpCS rX8]
    emit (Note (uTyName t ++ "_" ++ op))
    code
    return env2
  App (Lit (LPrim op)) a | Just (t, code) <- arith1 op -> do
    env1 <- evalToUnboxed arity depth env a
    emit (Note (uTyName t ++ "_" ++ op))
    emitInsns code
    return env1
  _ -> do
    compileToX0 arity depth env expr
    emit (Note "EVAL_UNBOX_EXP")
    emitCall "L_evala" jhEvala
    emitInsns [ldrOff rX0 rX0 8]
    return env

countApps :: Env -> Exp -> Int
countApps env e
  | isBoxedSafeArith env e = 1
countApps env (App f a)    = 1 + countApps env f + countApps env a
countApps _ _              = 0

compileFastApp :: Int -> Int -> Env -> Int -> Exp -> CG Int
compileFastApp arity depth env myIdx e
  | isBoxedSafeArith env e, Just t <- unboxedTy e = do
      _ <- evalToUnboxed arity depth env e
      emit (Note ("STORE_D" ++ uTyName t ++ " #" ++ show myIdx))
      emitMany (storeUnboxed t rBumpPtr (myIdx * 16))
      return (myIdx + 1)
compileFastApp arity depth env myIdx (App f a) = do
  next1 <- case f of
    App _ _ -> compileFastApp arity depth env (myIdx + 1) f
    _       -> return (myIdx + 1)
  next2 <- case a of
    App _ _ -> compileFastApp arity depth env next1 a
    _       -> return next1
  case f of
    App _ _ -> emitInsns [addImm rX8 rBumpPtr ((myIdx + 1) * 16)]
    _       -> loadLeafTo rX8 depth env f
  case a of
    App _ _ -> emitInsns [addImm rX9 rBumpPtr (next1 * 16)]
    _       -> loadLeafTo rX9 depth env a
  emit (Note ("STORE_AP #" ++ show myIdx))
  emitInsns
    [ strOff rX8 rBumpPtr (myIdx * 16)
    , strOff rX9 rBumpPtr (myIdx * 16 + 8)
    ]
  return next2
compileFastApp _ _ _ idx _ = return idx

-- Compile an expression into rX0, using a single contiguous bump check on the
-- fast path and an out-of-line per-cell ALLOC1 fallback on the slow path.
compileToX0 :: Int -> Int -> Env -> Exp -> CG ()
compileToX0 arity depth env expr =
  let k = countApps env expr
  in if k == 0
       then loadLeafTo rX0 depth env expr
       else if k > 255
         then do
           compileExpr arity depth env expr
           emitInsns [popReg rX0]
         else do
           lSlow <- freshLbl
           lJoin <- freshLbl
           emit (Note ("ALLOC_BLOCK " ++ show k))
           emitMany
             [ Insn (subReg rX8 rBumpEnd rBumpPtr)
             , Insn (cmpImm64 rX8 (k * 16))
             , BCondLabel condLO lSlow
             ]
           _ <- compileFastApp arity depth env 0 expr
           emitInsns
             [ movReg rX0 rBumpPtr
             , addImm rBumpPtr rBumpPtr (k * 16)
             ]
           emit (Label lJoin)
           emitStubs =<< captureCG (do
             emit (Label lSlow)
             emit (Note ("SLOW_BLOCK " ++ show k))
             compileExpr arity depth env expr
             emitInsns [popReg rX0]
             emit (BLabel lJoin))

captureCG :: CG () -> CG [AsmItem]
captureCG (CG m) = CG $ \ s ->
  let (_, s1) = m (s { cgCode = [] })
      items = reverse (cgCode s1)
  in (items, s1 { cgCode = cgCode s })

compileExpr :: Int -> Int -> Env -> Exp -> CG ()
compileExpr arity depth env expr = noteDepth (depth + 1) >> case expr of
  Var v -> compileVar depth env v
  Con k n -> do
    emit (Note ("PUSH_CON C_" ++ show k ++ "_" ++ show n))
    let w = fromIntegral (encodeNodePtr (Comb (C k n)))
    emitMany [LoadImm rX8 w "", Insn (pushReg rX8)]
  Lit (LPrim name) -> do
    t <- getPrimTag name
    emit (Note ("PUSH_PRIM " ++ name ++ " (tag " ++ show t ++ ")"))
    let w = fromIntegral (encodeNodePtr (Comb (Prim t)))
    emitMany [LoadImm rX8 w "", Insn (pushReg rX8)]
  Lit (LInt n)    -> addRef (unsafeCoerce n) >>= emitLoadRef (show n) depth
  Lit (LString s) -> addRef (unsafeCoerce s) >>= emitLoadRef (show s) depth
  Lit (LBytes b)  -> addRef (unsafeCoerce b) >>= emitLoadRef "bytes" depth
  Lit (LDouble d) -> addRef (unsafeCoerce d) >>= emitLoadRef (show d) depth
  Lit (LFloat f)  -> addRef (unsafeCoerce f) >>= emitLoadRef (show f) depth
  Lit (LInt64 i)  -> addRef (unsafeCoerce i) >>= emitLoadRef (show i) depth
  Lit (LInteger i)-> addRef (unsafeCoerce i) >>= emitLoadRef (show i) depth
  App f a
    | isBoxedSafeArith env expr, Just t <- unboxedTy expr -> do
        _ <- evalToUnboxed arity depth env expr
        emitBoxX0 t
    | otherwise -> do
        compileExpr arity depth env f
        compileExpr arity (depth + 1) env a
        emit (Note "MKAP")
        emitAlloc1
        emitInsns
          [ popPair rX9 rX8
          , strOff rX8 rX1 0
          , strOff rX9 rX1 8
          , pushReg rX1
          ]
  _ -> error ("Mhs.Compile: unsupported expression in non-tail position: " ++ show expr)

-- Compile a tail App (f a) by allocating only the (k - 1) child APs,
-- overwriting the redex node with (f, a), leaving redex at TOP(0), and
-- returning f in rX0 for L_evala_top.
compileTailAppToX0 :: Int -> Int -> Env -> Exp -> CG ()
compileTailAppToX0 arity depth env expr@(App f a) =
  let k = countApps env expr - 1   -- child APs only; root overwrites redex
      emitTailWriteFast = do
        case f of
          App _ _ -> emitInsns [addImm rX8 rBumpPtr 0]
          _       -> loadLeafTo rX8 depth env f
        let nextA = case f of App _ _ -> countApps env f; _ -> 0
        case a of
          App _ _ -> emitInsns [addImm rX9 rBumpPtr (nextA * 16)]
          _       -> loadLeafTo rX9 depth env a
        when (k > 0) $
          emitInsns [addImm rBumpPtr rBumpPtr (k * 16)]
        emit (Note ("OVERWRITE_REDEX (pop=" ++ show (depth + arity - 1) ++ ")"))
        emitInsns
          [ ldrOff rX10 rStackPtr ((depth + arity - 1) * 8)
          , addImm rStackPtr rStackPtr ((depth + arity - 1) * 8)
          , strOff rX8 rX10 0
          , strOff rX9 rX10 8
          , movReg rX0 rX8
          ]
  in if k == 0
       then emitTailWriteFast
       else if k > 255
         then do
           compileExpr arity depth env f
           compileExpr arity (depth + 1) env a
           emit (Note ("OVERWRITE_REDEX (pop=" ++ show (depth + arity - 1) ++ ")"))
           emitInsns
             [ popPair rX9 rX8
             , ldrOff rX10 rStackPtr ((depth + arity - 1) * 8)
             , addImm rStackPtr rStackPtr ((depth + arity - 1) * 8)
             , strOff rX8 rX10 0
             , strOff rX9 rX10 8
             , movReg rX0 rX8
             ]
         else do
           lSlow <- freshLbl
           lJoin <- freshLbl
           emit (Note ("ALLOC_BLOCK " ++ show k))
           emitMany
             [ Insn (subReg rX8 rBumpEnd rBumpPtr)
             , Insn (cmpImm64 rX8 (k * 16))
             , BCondLabel condLO lSlow
             ]
           next1 <- case f of
             App _ _ -> compileFastApp arity depth env 0 f
             _       -> return 0
           _ <- case a of
             App _ _ -> compileFastApp arity depth env next1 a
             _       -> return next1
           emitTailWriteFast
           emit (Label lJoin)
           emitStubs =<< captureCG (do
             emit (Label lSlow)
             emit (Note ("SLOW_BLOCK " ++ show k))
             compileExpr arity depth env f
             compileExpr arity (depth + 1) env a
             emit (Note ("OVERWRITE_REDEX (pop=" ++ show (depth + arity - 1) ++ ")"))
             emitInsns
               [ popPair rX9 rX8
               , ldrOff rX10 rStackPtr ((depth + arity - 1) * 8)
               , addImm rStackPtr rStackPtr ((depth + arity - 1) * 8)
               , strOff rX8 rX10 0
               , strOff rX9 rX10 8
               , movReg rX0 rX8
               ]
             emit (BLabel lJoin))
compileTailAppToX0 _ _ _ _ = error "Mhs.Compile.compileTailAppToX0: not App"

hasTailSelfCall :: Maybe String -> Int -> Exp -> Bool
hasTailSelfCall Nothing _ _ = False
hasTailSelfCall _ 0 _ = False
hasTailSelfCall (Just self) arity e0 = go e0
  where
    go (Case _ arms md) = any (go . snd) arms || maybe False go md
    go (Let1 v _ b)     = v /= self && go b
    go (App (App (Lit (LPrim "seq")) _) b) = go b
    go expr@(App _ _)   = case peelApps expr of
      (Var v, args) -> v == self && length args == arity
      _             -> False
    go _                = False

-- Return arithmetic of type t: overwrite the redex with the value node.
compileReturnUnboxed :: UTy -> Int -> Int -> Env -> Exp -> CG ()
compileReturnUnboxed t arity depth env expr = do
  _ <- evalToUnboxed arity depth env expr
  emit (Note ("RETURN_D" ++ uTyName t ++ " (pop=" ++ show (depth + arity) ++ ")"))
  emitInsns
    [ ldrOff rX9 rStackPtr ((depth + arity - 1) * 8)
    , addImm rStackPtr rStackPtr ((depth + arity) * 8)
    ]
  emitMany (storeUnboxed t rX9 0)
  emitInsns [movReg rX0 rX9]
  emitJump "L_evala_ret" jhEvalaRet

compileTail :: Maybe (String, Int, LabelId) -> Int -> Int -> Env -> Exp -> CG ()
compileTail selfLoop arity depth env expr = noteDepth depth >> case expr of
  Case (App (App (Lit (LPrim op)) a) b) arms Nothing
    | Just (t, cond) <- compareOp op
    , Just falseRhs <- findArm 0 arms
    , Just trueRhs  <- findArm 1 arms -> do
        emit (Note (uTyName t ++ "_CMP " ++ op))
        env1 <- evalToUnboxed arity depth env a
        env2 <- case b of
          Lit l | isIntTy t, Just (_, w) <- unboxedLit l, w < 4096 -> do
            emitInsns [cmpImm64 rX0 (fromIntegral w)]
            return env1
          _ -> do
            emitInsns [stpCS rX0]
            env' <- evalToUnboxed arity depth env1 b
            emitInsns (ldpCS rX8 : compareRegs t rX8 rX0)
            return env'
        lTrue <- freshLbl
        emit (BCondLabel cond lTrue)
        emit (Note "ARM False")
        compileTail selfLoop arity depth env2 falseRhs
        emit (Label lTrue)
        emit (Note "ARM True")
        compileTail selfLoop arity depth env2 trueRhs
    where
      findArm _ [] = Nothing
      findArm k ((PCon k' 0 [], rhs) : _) | k == k' = Just rhs
      findArm k (_ : rest) = findArm k rest
  Case scrut arms mdef -> do
    emit (Note "CASE_SCRUT")
    compileToX0 arity depth env scrut
    emit (Note "EVAL_SCRUT")
    emitCall "L_evala" jhEvala
    -- Without a default the arms cover all the constructors,
    -- so the last arm needs no test: it is what is left.
    let (tested, untested) =
          case mdef of
            Nothing | not (null arms) -> (init arms, [last arms])
            _                         -> (arms, [])
        compileArm (PCon k nn pvars, rhs) = do
          emit (Note ("ARM C_" ++ show k ++ "_" ++ show nn ++ " " ++ unwords pvars))
          let pEnv = [ (pv, Slot (depth + nn - 1 - j) False) | (pv, j) <- zip pvars [0 ..] ]
          compileTail selfLoop arity (depth + nn) (pEnv ++ env) rhs
    unless (null tested) $
      emitInsns [ubfxW rX10 rX0 13 11]          -- the constructor number
    when (isJust mdef) $
      emitInsns [lsrW rX11 rX0 24]              -- the number of fields
    armLbls <- mapM (const freshLbl) tested
    mapM_ (\ ((PCon k _ _, _), lbl) -> do
      emit (Note ("CASE_MATCH tag=" ++ show k ++ " -> L" ++ show lbl))
      emitInsns [cmpImm32 rX10 k]
      emit (BCondLabel condEQ lbl)) (zip tested armLbls)
    case mdef of
      Just defRhs -> do
        emit (Note "CASE_DEFAULT")
        emitInsns [addStackW rX11]
        compileTail selfLoop arity depth env defRhs
      Nothing | null arms -> emitJump "L_evala_top" jhEvalaTop  -- no alternatives, cannot happen
              | otherwise -> return ()
    mapM_ compileArm untested
    mapM_ (\ (arm, lbl) -> emit (Label lbl) >> compileArm arm) (zip tested armLbls)
  Let1 x e b
    | Just t <- unboxedTy e, isStrictIn x b -> do
        emit (Note ("LET1_STRICT_" ++ uTyName t ++ " " ++ x))
        env1 <- evalToUnboxed arity depth env e
        emitBoxX0 t
        compileTail selfLoop arity (depth + 1) ((x, DirectSlot depth True) : env1) b
  Let1 x e b -> do
    emit (Note ("LET1 " ++ x))
    compileToX0 arity depth env e
    emitInsns [pushReg rX0]
    compileTail selfLoop arity (depth + 1) ((x, DirectSlot depth False) : env) b
  App (App (Lit (LPrim "seq")) x) y -> do
    env1 <- evalSeqArg arity depth env x
    compileTail selfLoop arity depth env1 y
  App (App (Lit (LPrim op)) _) _
    | Just (t, _) <- arithOp2 op -> compileReturnUnboxed t arity depth env expr
  App (Lit (LPrim op)) _
    | Just (t, _) <- arith1 op -> compileReturnUnboxed t arity depth env expr
  App _ _
    | Just (self, origArity, lLoop) <- selfLoop
    , (Var v, args) <- peelApps expr
    , v == self
    , length args == origArity
    , Just (DirectSlot 1 True) <- lookup self env -> do
        emit (Note ("SELF_TAIL_CALL " ++ self))
        noteDepth (depth + origArity)
        -- Evaluate all new arguments onto stack (GC-safe), then store into param slots.
        mapM_ (\ (i, a) -> do
          compileToX0 arity (depth + i) env a
          emitInsns [pushReg rX0]) (zip [0 ..] args)
        let loopDepth = 2 + origArity
            curDepth  = depth + origArity
        mapM_ (\ i -> do
          let srcOff = (origArity - 1 - i) * 8
              dstOff = (curDepth - 1 - (2 + i)) * 8
          emitInsns [ldrOff rX8 rStackPtr srcOff, strOff rX8 rStackPtr dstOff]) [0 .. origArity - 1]
        emitInsns [addImm rStackPtr rStackPtr ((curDepth - loopDepth) * 8)]
        emit (BLabel lLoop)
  App _ _ -> do
    compileTailAppToX0 arity depth env expr
    emitJump "L_evala_top" jhEvalaTop
  _ -> do
    compileToX0 arity depth env expr
    emit (Note ("SETIND_REDEX (pop=" ++ show (depth + arity) ++ ")"))
    emitInsns
      [ ldrOff rX9 rStackPtr ((depth + arity - 1) * 8)
      , addImm rStackPtr rStackPtr ((depth + arity) * 8)
      , strOff rDindTag rX9 0
      , strOff rX0 rX9 8
      ]
    emitJump "L_evala_top" jhEvalaTop

compileFun :: Ctx -> Env -> Maybe String -> Exp -> ([AsmItem], [Word32], [DisasmLine], Int, [AnyType])
compileFun cx baseEnv selfName expr =
  let (params, body) = peelLams expr
      arity = length params
      useSelfLoop = hasTailSelfCall selfName arity body
      -- The self loop prologue pushes self and the arguments, 1 + arity words,
      -- and then keeps the redex and self below the arguments,
      -- so its depth 2 + arity is 2 words below the entry stack pointer.
      initState = CGState
        { cgNextLbl = 0, cgRefs = [], cgNRefs = 0, cgCode = [], cgStubs = []
        , cgSelfSlot  = if useSelfLoop then 1 else 0
        , cgMaxPush   = if useSelfLoop then 1 + arity else 0
        , cgDepthBase = if useSelfLoop then - arity else 0
        , cgHelpers = jh, cgTags = cxTags cx
        }
      jh = cxHelpers cx
      CG genClean = do
        lRet <- freshLbl
        when (arity > 0) $ do
          emit (Note ("CHECK_ARITY " ++ show arity))
          emitInsns [subReg rX8 rRstk rStackPtr, cmpImm64 rX8 (arity * 8)]
          emit (BCondLabel condLT lRet)
        if useSelfLoop
          then do
            lLoop <- freshLbl
            let Just self = selfName
                envLoop = (self, DirectSlot 1 True)
                       : [ (p, DirectSlot (2 + i) False) | (p, i) <- zip params [0 ..] ]
                       ++ baseEnv
            emit (Note "SELF_LOOP_PROLOGUE")
            emitInsns [pushReg rX0]
            mapM_ (\ i -> emitInsns
              [ ldrOff rX8 rStackPtr ((1 + 2 * i) * 8)
              , ldrOff rX8 rX8 8
              , pushReg rX8
              ]) [0 .. arity - 1]
            when (arity > 1) $ do
              -- Stack top->bottom: a_{arity-1}..a_0, self, AP_0..AP_{arity-2}, redex.
              -- Shift (a_{arity-1}..a_0, self) down by (arity - 1) slots over AP_0..AP_{arity-2}.
              mapM_ (\ k -> do
                let srcOff = (arity - k) * 8
                    dstOff = (2 * arity - 1 - k) * 8
                emitInsns [ldrOff rX8 rStackPtr srcOff, strOff rX8 rStackPtr dstOff]) [0 .. arity]
              emitInsns [addImm rStackPtr rStackPtr ((arity - 1) * 8)]
            emit (Label lLoop)
            lLoopBody <- freshLbl
            lYield <- freshLbl
            emit (Note "SLICE_CHECK")
            emitInsns [subsImm32 rGlobSlice rGlobSlice 1]
            emit (BCondLabel condLE lYield)
            emit (Label lLoopBody)
            emitStubs $
              [ Label lYield
              , Note "JIT_YIELD"
              ] ++ callAbs "L_jit_yield" (jhJitYield jh)
                ++ [BLabel lLoopBody]
            compileTail (Just (self, arity, lLoop)) 0 (2 + arity) envLoop body
          else do
            let env0 = maybe [] (\ v -> [(v, DirectSlot 0 True)]) selfName
                    ++ [ (p, Param i False) | (p, i) <- zip params [0 ..] ]
                    ++ baseEnv
            emit (Note "PUSH_SELF_ENTRY")
            emitInsns [pushReg rX0]
            compileTail Nothing arity 1 env0 body
        when (arity > 0) $ do
          emit (Label lRet)
          emit (Note "UNDERFLOW_RET")
          emitJump "L_evala_ret" jhEvalaRet
      (_, st) = genClean initState
      -- The code pushes on the pointer stack without checking for overflow,
      -- so check that there is room for all the pushes on entry.
      -- Like L_evala, which checks rstack_ptr > rstack_limit before each push.
      lStackErr = cgNextLbl st
      pushBytes = cgMaxPush st * 8
      stackCheck =
        [ Note ("CHECK_STACK " ++ show (cgMaxPush st)) ] ++
        (if pushBytes < 4096 then [Insn (subImm rX8 rStackPtr pushBytes)]
         else [LoadImm rX9 (fromIntegral pushBytes) "", Insn (subReg rX8 rStackPtr rX9)]) ++
        [ Insn (cmpReg rX8 rStackLimit)
        , BCondLabel condLO lStackErr
        ]
      stackErr =
        [ Label lStackErr
        , Note "STACK_OVERFLOW"
        ] ++ jumpAbs "L_evala_stackerr" (jhStackErr jh)
      items = stackCheck ++ reverse (cgCode st) ++ reverse (cgStubs st) ++ stackErr
      (insns, disasm) = assemble items
      refs  = reverse (cgRefs st)
  in (items, insns, disasm, arity, refs)

freeVars :: [String] -> Exp -> [String]
freeVars outerBound = nub . go []
  where
    go b (Var v) | v `elem` outerBound && v `notElem` b = [v]
                 | otherwise = []
    go b (Lam v e) = go (v : b) e
    go b (App f a) = go b f ++ go b a
    go b (Case s arms md) =
      go b s ++ concatMap (\ (PCon _ _ vs, e) -> go (vs ++ b) e) arms ++ maybe [] (go b) md
    go b (Let1 v e body) = go b e ++ go (v : b) body
    go b (Let bs body) =
      let b' = map fst bs ++ b
      in concatMap (go b' . snd) bs ++ go b' body
    go b (Array es) = concatMap (go b) es
    go _ _ = []

-- Lambda-lift inner Lams and non-tail Case/Let1 expressions into helper D_JIT nodes.
liftBody :: Ctx -> Env -> Int -> [String] -> Exp -> IO (Exp, Env, Int)
liftBody cx baseEnv nextId bound expr = liftTail baseEnv nextId bound expr
  where
    liftTail env n bnd e = case e of
      Case scrut arms md -> do
        (scrut', env1, n1) <- liftNonTail env n bnd scrut
        (arms', env2, n2)  <- liftArms env1 n1 bnd arms
        (md', env3, n3)    <- case md of
          Nothing -> return (Nothing, env2, n2)
          Just d  -> do (d', e', n') <- liftTail env2 n2 bnd d
                        return (Just d', e', n')
        return (Case scrut' arms' md', env3, n3)
      Let1 v rhs body -> do
        (rhs', env1, n1)  <- liftNonTail env n bnd rhs
        (body', env2, n2) <- liftTail env1 n1 (v : bnd) body
        return (Let1 v rhs' body', env2, n2)
      App f a -> do
        (f', env1, n1) <- liftNonTail env n bnd f
        (a', env2, n2) <- liftNonTail env1 n1 bnd a
        return (App f' a', env2, n2)
      Lam _ _ -> liftToHelper env n bnd e
      Let [(v, d)] (Var v') | v == v' -> liftRecLet env n bnd v d
      _ -> liftNonTail env n bnd e

    liftArms env n _ [] = return ([], env, n)
    liftArms env n bnd ((p@(PCon _ _ vs), rhs) : rest) = do
      (rhs', env1, n1)  <- liftTail env n (vs ++ bnd) rhs
      (rest', env2, n2) <- liftArms env1 n1 bnd rest
      return ((p, rhs') : rest', env2, n2)

    liftNonTail env n bnd e = case e of
      App f a -> do
        (f', env1, n1) <- liftNonTail env n bnd f
        (a', env2, n2) <- liftNonTail env1 n1 bnd a
        return (App f' a', env2, n2)
      Lit (LFFI name) -> do
        fn <- withCString name primFfiNode
        let hName = "__jit_ffi_" ++ show n
        return (Var hName, (hName, RefVal fn) : env, n + 1)
      Lam _ _    -> liftToHelper env n bnd e
      Case _ _ _ -> liftToHelper env n bnd e
      Let1 _ _ _ -> liftToHelper env n bnd e
      Let [(v, d)] (Var v') | v == v' -> liftRecLet env n bnd v d
      _ -> return (e, env, n)

    liftRecLet env n bnd v d = do
      let fvs = freeVars bnd (Let [(v, d)] (Var v))
          hName = "__jit_lift_" ++ show n
          recCall = foldl App (Var hName) (map Var fvs)
          d' = substVar v recCall d
          lifted = foldr Lam d' fvs
      (hVal, n1) <- compileLiftedFun cx env (n + 1) (Just hName) Nothing lifted
      return (foldl App (Var hName) (map Var fvs), (hName, RefVal hVal) : env, n1)

    liftToHelper env n bnd e = do
      let fvs = freeVars bnd e
          lifted = foldr Lam e fvs
          hName = "__jit_lift_" ++ show n
      (hVal, n1) <- compileLiftedFun cx env (n + 1) Nothing Nothing lifted
      return (foldl App (Var hName) (map Var fvs), (hName, RefVal hVal) : env, n1)

substVar :: String -> Exp -> Exp -> Exp
substVar v repl = go
  where
    go e@(Var w) | w == v    = repl
                 | otherwise = e
    go (Lam w b) | w == v    = Lam w b
                 | otherwise = Lam w (go b)
    go (App f a)             = App (go f) (go a)
    go (Case s arms md)      =
      Case (go s)
           [ (p, if v `elem` vs then rhs else go rhs) | (p@(PCon _ _ vs), rhs) <- arms ]
           (go <$> md)
    go (Let1 w rhs b)        = Let1 w (go rhs) (if w == v then b else go b)
    go (Let bs b)
      | v `elem` map fst bs  = Let bs b
      | otherwise            = Let [ (w, go rhs) | (w, rhs) <- bs ] (go b)
    go (Array es)            = Array (map go es)
    go e                     = e

compileLiftedFun :: Ctx -> Env -> Int -> Maybe String -> Maybe AnyType -> Exp -> IO (AnyType, Int)
compileLiftedFun cx baseEnv nextId selfName mOrig expr = do
  let (params, body) = peelLams expr
      bound0 = maybeToList selfName ++ params
  (body', extEnv, nextId') <- liftBody cx baseEnv nextId bound0 body
  let liftedExpr = foldr Lam body' params
      (items, insns, disasm, arity, refs) = compileFun cx extEnv selfName liftedExpr
  when (cxDiag cx) $ do
    putStrLn $ "=== JIT" ++ maybe "" (" " ++) selfName ++ " arity=" ++ show arity ++ " ninsns=" ++ show (length insns) ++ " nrefs=" ++ show (length refs) ++ " ==="
    putStrLn "-- IR / Little Assembly --"
    putStr (ppLittleAsm items)
    putStrLn "-- ARM64 Machine Code --"
    putStr (ppDisasm disasm)
  arr <- mkRefsArray refs
  val <- withArray insns $ \ p ->
    primMkJit p (length insns * 4) arity arr mOrig
  return (val, nextId')

compileDef :: Ctx -> Env -> String -> Exp -> IO AnyType
compileDef cx env name expr =
  fst <$> compileLiftedFun cx env 0 (Just name) Nothing expr

mkJitStub :: JitHelpers -> IO (Ptr (), AnyType)
mkJitStub jh = do
  let (insns, _) = assemble $
        Insn (ldrOff rX0 rX1 (jitDescRefs info)) -- x1 is the struct jit_desc *, load jd_refs[0]
        : jumpAbs "L_evala_top" (jhEvalaTop jh)
  withArray insns $ \ p ->
    primMkJitStub p (length insns * 4)

compileDefs :: Ctx -> Env -> [(String, Exp)] -> IO Env
compileDefs _ env [] = return env
compileDefs cx env defs = do
  phs <- mapM (\ _ -> mkJitStub (cxHelpers cx)) defs
  let env' = zipWith (\ (v, _) (_, p) -> (v, RefVal p)) defs phs ++ env
  zipWithM_ (\ (v, d) (ptr, _) -> do
    val <- compileDef cx env' v d
    primSetJitRef ptr val) defs phs
  return env'

mkRefsArray :: [AnyType] -> IO (IOArray AnyType)
mkRefsArray [] = primArrAlloc 0 (unsafeCoerce (0 :: Int))
mkRefsArray rs@(r0 : _) = do
  arr <- primArrAlloc (length rs) r0
  mapM_ (uncurry (primArrWrite arr)) (zip [0 ..] rs)
  return arr

compileWith :: forall a . Bool -> a -> IO a
compileWith diag x = do
  mjh <- getJitHelpers
  case mjh of
    Nothing -> error "Mhs.Compile.compile: native JIT is not supported in this runtime"
    Just jh -> do
      me <- extract 4000 x
      case me of
        Nothing -> return x
        Just ex -> do
          let (rawProg, refs) = extractionProg ex
              Prog defs e = decompile rawProg
          tags <- getTagTable
          let cx = Ctx { cxDiag = diag, cxHelpers = jh, cxTags = tags }
          refEnv <- mapM (\ (nm, p) -> do v <- primPtrToNode p; return (nm, RefVal v)) refs
          let (selfName, expr, otherDefs) = case e of
                Var v | Just d <- lookup v defs -> (Just v, d, filter ((/= v) . fst) defs)
                Let [(v, d)] (Var v') | v == v' -> (Just v, d, defs)
                _ -> (Nothing, e, defs)
              (params, _) = peelLams expr
              -- The other definitions can also use the function itself, which then needs a stub too.
              selfUsed = case selfName of
                Just v  -> any (not . null . freeVars [v] . snd) otherDefs
                Nothing -> False
          res <- if null params
                   then return x
                   else do
                     mSelfStub <- if selfUsed then Just <$> mkJitStub jh else return Nothing
                     let selfEnv = [ (v, RefVal p) | Just v <- [selfName], Just (_, p) <- [mSelfStub] ]
                     baseEnv <- compileDefs cx (selfEnv ++ refEnv) otherDefs
                     (val, _) <- compileLiftedFun cx baseEnv 0 selfName (Just (unsafeCoerce x)) expr
                     case mSelfStub of
                       Just (ptr, _) -> primSetJitRef ptr val
                       Nothing       -> return ()
                     return (unsafeCoerce val)
          nodeAddr x `seq` return res

-- | Compile a function to native ARM64 machine code.
-- Returns a compiled version of the function, or the value itself if not a function,
-- or errors out if JIT compilation is unavailable or fails.
compileIO :: forall a . a -> IO a
compileIO = compileWith False

-- | Pure wrapper around 'compileIO' using 'unsafePerformIO'.
compile :: forall a . a -> a
compile = unsafePerformIO . compileIO

-- | Behave like the original function for @n@ calls, then JIT-compile it
-- and switch to the compiled version for subsequent calls.
compileAfter :: forall a b . Int -> (a -> b) -> (a -> b)
compileAfter n f = unsafePerformIO $ do
  r <- newIORef (Left n :: Either Int (a -> b))
  return $ \ x -> unsafePerformIO $ do
    st <- readIORef r
    g <- case st of
      Right c -> return c
      Left k | k > 0 -> do
        writeIORef r (Left (k - 1))
        return f
      Left _ -> do
        writeIORef r (Right f)
        mjh <- getJitHelpers
        c <- case mjh of
          Nothing -> return f
          Just _  -> compileIO f
        writeIORef r (Right c)
        return c
    return (g x)

-- | Like 'compileIO', but prints the intermediate assembly IR and ARM64 disassembly.
compileDiag :: forall a . a -> IO a
compileDiag = compileWith True
