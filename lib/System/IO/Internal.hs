module System.IO.Internal(
  FilePath,
  BFILE,
  Handle, HandleState(..),
  IOMode(..), ioModeToHMode,
  mkHandle, unsafeHandle, stdHandle,
  withHandleRd, withHandleWr, withHandleAny, withHandleLocked,
  getHandleState, modifyHandleState,
  killHandle,
  addTransducer) where
import qualified Prelude()
import Primitives
import Control.Applicative
import Control.Error
import Control.Exception.Internal(mask, onException)
import Control.Monad
import Control.Monad.Fail
import Data.Bool
import Data.Char
import Data.Enum
import Data.Eq
import Data.Function
import Data.List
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
  show (StdHandle _ _ _ s) = "Handle(" ++ s ++ ")"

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

stdHandle :: Int -> ForeignPtr BFILE -> HandleState -> String -> Handle
stdHandle = StdHandle

unsafeHandle :: ForeignPtr BFILE -> HandleState -> String -> Handle
unsafeHandle fp m desc = unsafePerformIO $ do
  st <- newMVarH m
  return (Handle fp st desc)

handleMVar :: Handle -> IO (MVar HandleState)
handleMVar (Handle _ st _) = return st
handleMVar (StdHandle idx _ initSt _) = primStdMVar idx initSt

handleDesc :: Handle -> [Char]
handleDesc (Handle _ _ d) = d
handleDesc (StdHandle _ _ _ d) = d

withHandle :: Handle -> (Ptr BFILE -> IO a) -> IO a
withHandle (Handle fp _ _) io = do
  a <- io (primForeignPtrToPtr fp)
  seq fp (return a)  -- hold on to fp so it's not gc():ed
withHandle (StdHandle _ fp _ _) io = do
  a <- io (primForeignPtrToPtr fp)
  seq fp (return a)

withHandleM :: [HandleState] -> Handle -> (Ptr BFILE -> IO a) -> IO a
withHandleM ms h@(Handle _ st _) io =
  withMVarH st $ \ m -> do
    unless (m `elem` ms) (error "Bad Handle mode")
    withHandle h io
withHandleM ms h@(StdHandle idx _ initSt _) io = do
  st <- primStdMVar idx initSt
  withMVarH st $ \ m -> do
    unless (m `elem` ms) (error "Bad Handle mode")
    withHandle h io

withHandleRd :: Handle -> (Ptr BFILE -> IO a) -> IO a
withHandleRd = withHandleM [HRead, HReadWrite]

withHandleWr :: Handle -> (Ptr BFILE -> IO a) -> IO a
withHandleWr = withHandleM [HWrite, HReadWrite]

withHandleAny :: Handle -> (Ptr BFILE -> IO a) -> IO a
withHandleAny = withHandle

withHandleLocked :: Handle -> (HandleState -> Ptr BFILE -> IO a) -> IO a
withHandleLocked h io = do
  st <- handleMVar h
  withMVarH st $ \ m ->
    withHandle h (io m)

getHandleState :: Handle -> IO HandleState
getHandleState h = handleMVar h >>= primReadMVar

modifyHandleState :: Handle -> (HandleState -> IO (HandleState, a)) -> IO a
modifyHandleState h io = do
  st <- handleMVar h
  modifyMVarH st io

foreign import ccall "&closeb" c_close :: FunPtr (Ptr BFILE -> IO ())

{-
primSetDesc :: [Char] -> ForeignPtr BFILE -> IO ()
primSetDesc = _primitive "fpstr"
-}

-- Create a Handle with the appropriate finalizer.
mkHandle :: [Char] -> Ptr BFILE -> HandleState -> IO Handle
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
killHandle (StdHandle _ _ _ _) =
  return ()

addTransducer :: (Ptr BFILE -> IO (Ptr BFILE)) -> Handle -> IO Handle
addTransducer trans h = do
  st <- handleMVar h
  withMVarH st $ \ mode ->
    withHandle h $ \ p -> do        -- unwrap handle
      p' <- trans p                 -- add transducer
      killHandle h                  -- old handle should not be finalized,
      mkHandle ("trans-" ++ handleDesc h) p' mode         --   because the new handle will do that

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
