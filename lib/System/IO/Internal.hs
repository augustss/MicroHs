module System.IO.Internal(
  FilePath,
  BFILE,
  Handle, HandleState(..),
  IOMode(..), ioModeToHMode,
  mkHandle, unsafeHandle, stdHandle,
  withHandleRd, withHandleWr, withHandleAny, withHandleLocked,
  getHandleState, getHandleMVar, modifyHandleMVar,
  killHandle,
  mkCloseable, closeCloseable,
  addTransducer) where
import qualified Prelude()
import Primitives
import Control.Applicative
import Control.Error
import Control.Exception.Internal(mask, onException)
import Control.Monad.Internal
import Control.Monad.Fail
import Data.Bool
import Data.Char
import Data.Enum
import Data.Eq
import Data.Function
import Data.OldList
import Data.Ord
import Data.Tuple
import {-# SOURCE #-} Data.Typeable
--import Foreign.ForeignPtr  causes import cycle
import Foreign.Ptr
import System.IO_Handle
import System.IO.Unsafe
import Text.Show

newMVarH :: a -> IO (MVar a)
newMVarH v = do
  mv <- primNewEmptyMVar
  primPutMVar mv v
  return mv

withMVarH :: MVar a -> (a -> IO b) -> IO b
withMVarH mv io =
  mask $ \ restore -> do
    a <- primTakeMVar mv
    b <- restore (io a) `onException` primPutMVar mv a
    primPutMVar mv a
    return b

modifyMVarH :: MVar a -> (a -> IO (a, b)) -> IO b
modifyMVarH mv io =
  mask $ \ restore -> do
    a <- primTakeMVar mv
    (a', b) <- restore (io a) `onException` primPutMVar mv a
    primPutMVar mv a'
    return b

instance Eq Handle where
  h == h'  =
    unsafePerformIO $
    withHandleAny h $ \ p ->
    withHandleAny h' $ \ p' ->
    pure (p == p')

instance Show Handle where
  show (Handle _ _ s) = "Handle(" ++ s ++ ")"

-----

type FilePath = String

data IOMode = ReadMode | WriteMode | AppendMode | ReadWriteMode
  deriving (Eq, Ord, Enum, Show)

ioModeToHMode :: IOMode -> HandleState
ioModeToHMode ReadMode = HRead
ioModeToHMode WriteMode = HWrite
ioModeToHMode AppendMode = HWrite
ioModeToHMode ReadWriteMode = HReadWrite

primStdMVar :: forall a . Int -> a -> IO (MVar a)
primStdMVar = _primitive "IO.stdmvar"

-- The standard handles (0=stdin, 1=stdout, 2=stderr) use the per-engine MVar
-- from IO.stdmvar.  The runtime knows about these MVars and can serialize them,
-- which it cannot do with an ordinary MVar.
stdHandle :: Int -> ForeignPtr BFILE -> (HandleState, BufferMode) -> String -> Handle
stdHandle idx fp m desc = Handle fp (unsafePerformIO (primStdMVar idx m)) desc

unsafeHandle :: ForeignPtr BFILE -> (HandleState, BufferMode) -> String -> Handle
unsafeHandle fp m desc = unsafePerformIO $ do
  st <- newMVarH m
  return (Handle fp st desc)

withHandle :: Handle -> (Ptr BFILE -> IO a) -> IO a
withHandle (Handle fp _ _) io = do
  a <- io (primForeignPtrToPtr fp)
  seq fp (return a)  -- hold on to fp so it's not gc():ed

withHandleM :: [HandleState] -> Handle -> (Ptr BFILE -> IO a) -> IO a
withHandleM ms h@(Handle _ st _) io =
  withMVarH st $ \ (m,_) -> do
    unless (m `elem` ms) (error "Bad Handle mode")
    withHandle h io

withHandleRd :: Handle -> (Ptr BFILE -> IO a) -> IO a
withHandleRd = withHandleM [HRead, HReadWrite]

withHandleWr :: Handle -> (Ptr BFILE -> IO a) -> IO a
withHandleWr = withHandleM [HWrite, HReadWrite]

withHandleAny :: Handle -> (Ptr BFILE -> IO a) -> IO a
withHandleAny = withHandle

withHandleLocked :: Handle -> (HandleState -> Ptr BFILE -> IO a) -> IO a
withHandleLocked h@(Handle _ st _) io =
  withMVarH st $ \ (m,_) ->
    withHandle h (io m)

getHandleMVar :: Handle -> IO (HandleState, BufferMode)
getHandleMVar (Handle _ st _) = primReadMVar st

getHandleState :: Handle -> IO HandleState
getHandleState h = fst <$> getHandleMVar h

modifyHandleMVar :: Handle -> ((HandleState, BufferMode) -> IO ((HandleState, BufferMode), a)) -> IO a
modifyHandleMVar (Handle _ st _) = modifyMVarH st

foreign import ccall "&closeb" c_close :: FunPtr (Ptr BFILE -> IO ())
foreign import ccall unsafe "add_closeable" c_add_closeable :: Ptr BFILE -> IO (Ptr BFILE)
foreign import ccall unsafe "closeb_inner"  c_closeb_inner  :: Ptr BFILE -> IO ()

{-
primSetDesc :: [Char] -> ForeignPtr BFILE -> IO ()
primSetDesc = _primitive "fpstr"
-}

-- Create a Handle with the appropriate finalizer.
mkHandle :: [Char] -> Ptr BFILE -> (HandleState, BufferMode) -> IO Handle
mkHandle desc p mode = do
  fp <- primNewForeignPtr p
  primAddFinalizer c_close fp
{-
  primSetDesc desc fp
-}
  rmode <- newMVarH mode
  return (Handle fp rmode desc)

-- When a handle is closed, we must remove the c_close finalizer.
killHandle :: Handle -> IO ()
killHandle (Handle fp _ _) =
  primAddFinalizer (primIntToFunPtr (0::Int)) fp

-- Wrap the handle's BFILE in a closeable wrapper and transfer ownership
-- from the handle's ForeignPtr to the returned ForeignPtr.  Calling
-- closeCloseable closes the underlying BFILE immediately while leaving the
-- wrapper safely readable (returning EOF) until GC frees it.
mkCloseable :: Handle -> IO (ForeignPtr BFILE)
mkCloseable h =
  withHandleAny h $ \ p -> do
    q <- c_add_closeable p
    bfp <- primNewForeignPtr q
    primAddFinalizer c_close bfp
    killHandle h
    return bfp

closeCloseable :: ForeignPtr BFILE -> IO ()
closeCloseable bfp = do
  c_closeb_inner (primForeignPtrToPtr bfp)
  seq bfp (return ())

addTransducer :: (Ptr BFILE -> IO (Ptr BFILE)) -> Handle -> IO Handle
addTransducer trans h@(Handle _ st desc) =
  withMVarH st $ \ mode ->
    withHandle h $ \ p -> do        -- unwrap handle
      p' <- trans p                 -- add transducer
      killHandle h                  -- old handle should not be finalized,
      mkHandle ("trans-" ++ desc) p' mode         --   because the new handle will do that

----------------------------------------

instance Functor IO where
  fmap f ioa       = ioa `primBind` \ a -> primReturn (f a)
  a <$ iob         = iob `primThen` primReturn a

instance Applicative IO where
  pure             = primReturn
  iof <*> ioa      = iof `primBind` \ f -> ioa `primBind` \ a -> primReturn (f a)
  (*>)             = primThen
  ioa <* iob       = ioa `primBind` \ a -> iob `primThen` primReturn a
  liftA2 f ioa iob = ioa `primBind` \ a -> iob `primBind` \ b -> primReturn (f a b)

instance Monad IO where
  (>>=)            = primBind
  (>>)             = primThen
  return           = primReturn

instance MonadFail IO where
  fail         = error
