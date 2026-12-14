-- Copyright 2026 Lennart Augustsson
-- See LICENSE file for full license.
--
-- Concurrent MicroHs engines, each running in its own OS thread with its own
-- heap, stack, and Haskell thread scheduler, communicating by ByteString
-- messages.
module Mhs.Engine(
  EngineId,
  EngineParams(..),
  defaultEngineParams,
  EngineException(..),
  newEngine,
  newEngineFromBS,
  sendEngine,
  trySendEngine,
  receive,
  tryReceive,
  myEngineId,
  ) where
import Control.Concurrent.MVar(MVar, takeMVar, tryTakeMVar)
import Control.Exception(Exception(..), throwIO)
import Control.Monad(unless)
import Data.ByteString(ByteString)
import qualified Data.ByteString.Char8 as BS8
import Data.Hashable(Hashable(..))
import Primitives(primEngineId)
import System.IO.Serialize(writeSerializedBS)

-- | Abstract identifier for a running engine.  IDs are monotonic and never
-- reused within a process.
newtype EngineId = EngineId Int
  deriving (Eq, Ord)

instance Show EngineId where
  show (EngineId i) = "EngineId#" ++ show i

instance Hashable EngineId where
  hashWithSalt s (EngineId i) = hashWithSalt s i

-- | Configuration for a new engine.  A zero 'heapSize' or 'stackSize' inherits
-- the creator's setting; an empty 'engineArgs' uses the default program name.
data EngineParams = EngineParams
  { heapSize   :: Int
  , stackSize  :: Int
  , engineArgs :: [String]
  }
  deriving (Eq, Show)

-- | Default engine parameters: inherit creator heap and stack sizes, default args.
defaultEngineParams :: EngineParams
defaultEngineParams = EngineParams
  { heapSize   = 0
  , stackSize  = 0
  , engineArgs = []
  }

-- | Exceptions raised by engine operations.
data EngineException
  = EnginesUnsupported String
  | InvalidEngineParams String
  | EngineCreationFailed String
  | EngineNotFound EngineId
  | EngineSendFailed EngineId String
  deriving (Eq, Show)

instance Exception EngineException

primNewEngine :: Int -> Int -> [ByteString] -> ByteString -> IO Int
primNewEngine = _primitive "IO.newengine"

primSendEngine :: Int -> ByteString -> IO Int
primSendEngine = _primitive "IO.sendengine"

primMailbox :: IO (MVar ByteString)
primMailbox = _primitive "IO.mailbox"

-- | Start a new engine from already-serialized (or compiled) combinator code.
newEngineFromBS :: EngineParams -> ByteString -> IO EngineId
newEngineFromBS params code = do
  eid <- primNewEngine (heapSize params) (stackSize params) (map BS8.pack (engineArgs params)) code
  case eid of
    n | n > 0 -> return (EngineId n)
    -1        -> throwIO (EnginesUnsupported "newEngine: concurrent engines not supported")
    -2        -> throwIO (InvalidEngineParams "newEngine: negative heapSize or stackSize")
    -3        -> throwIO (EngineCreationFailed "newEngine: failed to allocate or start engine")
    n         -> throwIO (EngineCreationFailed ("newEngine: error " ++ show n))

-- | Serialize an @IO ()@ action and run it in a new concurrent engine.
newEngine :: EngineParams -> IO () -> IO EngineId
newEngine params action =
  writeSerializedBS action >>= newEngineFromBS params

-- | Send a message to an engine.  Returns 'False' if no live engine has the
-- given ID, and throws on other errors (e.g. when engines are unsupported).
trySendEngine :: EngineId -> ByteString -> IO Bool
trySendEngine eid@(EngineId i) msg = do
  rc <- primSendEngine i msg
  case rc of
    0  -> return True
    -2 -> return False
    -1 -> throwIO (EnginesUnsupported "sendEngine: concurrent engines not supported")
    -3 -> throwIO (EngineSendFailed eid "out of memory")
    n  -> throwIO (EngineSendFailed eid ("error " ++ show n))

-- | Send a message to an engine, throwing 'EngineNotFound' if it does not exist.
sendEngine :: EngineId -> ByteString -> IO ()
sendEngine eid msg = do
  ok <- trySendEngine eid msg
  unless ok $ throwIO (EngineNotFound eid)

-- | Receive the next message from this engine's mailbox, blocking only the
-- calling Haskell thread until a message arrives.
receive :: IO ByteString
receive = primMailbox >>= takeMVar

-- | Non-blocking receive: returns 'Nothing' if no message is currently queued.
tryReceive :: IO (Maybe ByteString)
tryReceive = primMailbox >>= tryTakeMVar

-- | Return the 'EngineId' of the calling engine.
myEngineId :: IO EngineId
myEngineId = EngineId <$> primEngineId
