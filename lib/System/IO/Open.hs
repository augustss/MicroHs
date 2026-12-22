module System.IO.Open(
  stdin, stdout, stderr,
  openFileM,
  openBinaryFileM,
  ) where
import qualified Prelude()              -- do not import Prelude
import Primitives(ForeignPtr, IO, Int)
import Control.Monad
import Data.Char
import Data.Function
import Data.Functor
import Data.List_Type
import Data.Maybe
import Foreign.C.String
import Foreign.Ptr
import Mhs.Builtin
import System.IO.Internal
import System.IO_Handle(BufferMode(..))

-- Functions returning Handles
-- These can be based on FILE or file descriptors.

primStdin        :: ForeignPtr BFILE
primStdin         = _primitive "IO.stdin"
primStdout       :: ForeignPtr BFILE
primStdout        = _primitive "IO.stdout"
primStderr       :: ForeignPtr BFILE
primStderr        = _primitive "IO.stderr"

data FILE

-- FILE stuff
foreign import ccall unsafe "fopen"        c_fopen        :: CString -> CString -> IO (Ptr FILE)
foreign import ccall unsafe "add_FILE"     c_add_FILE     :: Ptr FILE           -> IO (Ptr BFILE)
foreign import ccall unsafe "add_utf8"     c_add_utf8     :: Ptr BFILE          -> IO (Ptr BFILE)

stdin  :: Handle
stdin  = stdHandle (0::Int) primStdin  (HRead, LineBuffering)  "stdin"
stdout :: Handle
stdout = stdHandle (1::Int) primStdout (HWrite, LineBuffering) "stdout"
stderr :: Handle
stderr = stdHandle (2::Int) primStderr (HWrite, NoBuffering)   "stderr"

openFILEM :: FilePath -> IOMode -> Bool -> IO (Maybe (Ptr FILE))
openFILEM p m bin = do
  let
    suffix = if bin then "b" else ""
    tryOpen mode = withCAString p $ \cp -> withCAString (mode ++ suffix) $ \cm -> c_fopen cp cm
  h <- case m of
        ReadMode      -> tryOpen "r"
        WriteMode     -> tryOpen "w"
        AppendMode    -> tryOpen "a"
        ReadWriteMode -> do
          h1 <- tryOpen "r+"
          if h1 == nullPtr then tryOpen "w+" else return h1
  if h == nullPtr then
    return Nothing
   else
    return (Just h)

openFileM :: FilePath -> IOMode -> IO (Maybe Handle)
openFileM fn m = do
  mf <- openFILEM fn m False
  case mf of
    Nothing -> return Nothing
    Just p -> do { q <- c_add_utf8 =<< c_add_FILE p; Just <$> mkHandle fn q (ioModeToHMode m, LineBuffering) }

openBinaryFileM :: String -> IOMode -> IO (Maybe Handle)
openBinaryFileM fn m = do
  mf <- openFILEM fn m True
  case mf of
    Nothing -> return Nothing
    Just p -> do { q <- c_add_FILE p; Just <$> mkHandle fn q (ioModeToHMode m, LineBuffering) }
