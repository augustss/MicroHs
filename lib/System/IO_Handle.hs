module System.IO_Handle(BFILE, Handle(..), HandleState(..), BufferMode(..)) where
import qualified Prelude()
import Primitives
import Data.Bool
import Data.Eq
import Data.Maybe_Type
import {-# SOURCE #-} Data.Typeable

-- A handle is a ForeignPtr to a C BFILE transducer.
-- It needs to be a ForeignPtr so it can have a finalizer
-- that closes the underlying BFILE when the Handle is gc():ed.

data BFILE  -- tag used for C pointers to BFILE structs
  deriving ()

data Handle = Handle (ForeignPtr BFILE) (MVar (HandleState, BufferMode)) [Char]

data HandleState = HRead | HWrite | HReadWrite | HSemiClosed (Maybe (ForeignPtr BFILE)) | HClosed

instance Eq HandleState where
  HRead          == HRead          = True
  HWrite         == HWrite         = True
  HReadWrite     == HReadWrite     = True
  HSemiClosed _  == HSemiClosed _  = True
  HClosed        == HClosed        = True
  _              == _              = False

data BufferMode = NoBuffering | LineBuffering | BlockBuffering (Maybe Int)
  deriving (Eq)
