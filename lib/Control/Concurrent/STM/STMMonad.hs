-----------------------------------------------------------------------------
-- |
-- Module      :  Control.Concurrent.SHFSTM
-- Copyright   :  (c) D. Sabel, Goethe-University, Frankfurt a.M., Germany
-- License     :  BSD-style 
-- 
-- Maintainer  :  sabel <at> ki.cs.uni-frankfurt.de
-- Stability   :  experimental
-- Portability :  non-portable (needs GHC and extensions)
--
--  
-- This module implements the interface to the STM implementation.
-----------------------------------------------------------------------------


module Control.Concurrent.STM.STMMonad (
  -- * Types
  STM,
  TVar,
  -- * Operations in the 'STM'-monad
  newTVar,
  readTVar,
  writeTVar,
  retry,
  orElse,
  -- * Execution of 'STM'-transactions
  atomically,
  newTVarIO,
  --
  throwSTM,
  catchSTM,
  ) where

import Prelude hiding(catch)
import System.IO.Unsafe
import Data.IORef
import qualified Data.List
import Control.Concurrent.STM.Internal.Map as Map
import Control.Concurrent.STM.Internal.Set as Set
import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.Maybe
import Data.Typeable
import Control.Concurrent.STM.Internal
import Control.Concurrent.STM.Internal.TVar
-- | The STM-monad




-- The  data type STM, the operations store the continuation    
data STM a = Return a 
           | forall b. NewTVar b (TVar b -> STM a)
           | forall b. ReadTVar (TVar b) (b -> STM a)
           | forall b. WriteTVar (TVar b) b (STM a)
           | Retry  
           | forall b. OrElse (STM b) (STM b) (b -> STM a) 
           | forall e. Exception e => Throw e
           | forall e b. Exception e => Catch (STM b) (e -> STM b) (b -> STM a)


instance Functor STM where
  fmap f x = x >>= (return . f)

instance Applicative STM where
  pure = Return
  (<*>) = ap
   
-- | The monad instance for 'STM'
instance Monad STM where
  return = Return
  m >>= f = 
    case m of
      Return x -> f x
      Retry  -> Retry
      NewTVar x cont -> NewTVar x (cont >=> f)
      ReadTVar x cont -> ReadTVar x (cont >=> f)
      WriteTVar v x cont -> WriteTVar v x (cont >>= f)
      OrElse a1 a2 cont -> OrElse a1 a2 (cont >=> f)
      Throw e -> Throw e
      Catch a h cont -> Catch a h (cont >=> f)
      

-- | 'newTVar' creates a new 'TVar' in the 'STM' monad

newTVar :: a             -- ^ the content of the TVar
        -> STM (TVar a)  -- ^ the result
newTVar a = NewTVar a return

-- | 'readTVar' reads the content of a 'TVar' in the 'STM' monad

readTVar :: TVar a       -- ^ the to-be-read 'TVar'
            -> STM a     -- ^ the result is an 'STM' action that returns the read content of the 'TVar'
readTVar a = ReadTVar a return


-- | 'writeTVar' writes new content into a 'TVar' in the 'STM' monad
writeTVar :: TVar a  -- ^ the to-be-written 'TVar'
          -> a       -- ^ the new content
          -> STM ()
writeTVar v x = WriteTVar v x (return ())


throwSTM :: Exception e => e -> STM a
throwSTM e = Throw e

catchSTM :: Exception e => STM a -> (e -> STM a) -> STM a
catchSTM act handle = Catch act handle return

-- | 'orElse' composes two transactions: 
-- 
-- In 'orElse' @e1@ @e2@ first the transaction @e1@ is executed.
-- If it is successful (i.e. commits), then 'orElse' @e1@ @e2@ is successful.
-- If a 'retry' pops up, then 'orElse' @e1@ @e2@ proceeds with @e2@ ignoring
-- then effects made by execution of @e1@.

orElse :: STM a    -- ^ the first transaction
          -> STM a -- ^ the second transaction
          -> STM a -- ^ the composed transaction
          
orElse a1 a2 = OrElse a1 a2 return

-- | 'retry' aborts and restarts a transaction
--
--   Note that 'retry' has a /different/ semantics if it is used inside an argument of 'orElse':
--
--   If 'retry' pops up in the left @e1@ argument of 'orElse' @e1@ @e2@, then the transaction 
--   corresponding to @ e1 @ is roll-back and transaction @e2@ is executed.
--
--   If 'retry' pops up in the right argument @e2@, then it behaves like a ususal 'retry'

retry :: STM a
retry = Retry
  

-- | 'newTVarIO' creates new 'TVar' in the 'IO'-monad,
--
--   @ newTVarIO a @ is equivalent to 'atomically' @(@'newTVar'@ a)@
newTVarIO :: a            -- ^ the content of the TVar
          -> IO (TVar a)  -- ^ the result is a TVar in the 'IO'-monad
newTVarIO x = atomically (newTVar x)

   
-- | 'atomically' executes an 'STM' transaction atomically in the 'IO'-monad
atomically :: STM a -> IO a
atomically act = do
  tlog <- emptyTLOG
  res <- catch (Right <$> performSTM tlog act)
               (\ (e :: SomeException) -> do
                  deactivateTLOG tlog
                  uninterruptibleMask_ (globalRetry tlog)
                  return (Left e))
  case res of
    Right a -> return a
    Left e ->
      case fromException e of
        Just RetryException -> atomically act
        Nothing -> throwIO e


performSTM :: TLOG -> STM a -> IO a
performSTM tlog act =
  case act of 
    Return a -> do
               commit tlog
               return a
    Retry  -> waitForExternalRetry
    NewTVar x cont -> do
                       tv <- newTVarWithLog tlog x
                       performSTM tlog (cont tv) 
    ReadTVar x cont -> do 
                        res <- readTVarWithLog tlog x
                        performSTM tlog (cont res) 
    WriteTVar v x cont -> do
                           writeTVarWithLog tlog v x
                           performSTM tlog cont 
    OrElse act1 act2 cont -> do           
                              orElseWithLog tlog -- adjust for left orElse
                              resl <- performLeftSafe tlog act1
                              case resl of
                                Right a -> do
                                             orCommitWithLog tlog
                                             performSTM tlog (cont a)
                                Left Nothing -> do
                                             orRetryWithLog tlog
                                             performSTM tlog (act2 >>= cont)
                                Left (Just se) -> do
                                             orRetryWithLog tlog
                                             throwIO se
    Throw e -> throwIO e
    Catch act1 h cont -> do
                           orElseWithLog tlog
                           resl <- performLeftSafe tlog act1
                           case resl of
                             Right a -> do
                                          orCommitWithLog tlog
                                          performSTM tlog (cont a)
                             Left Nothing -> do
                                          orRetryWithLog tlog
                                          waitForExternalRetry
                             Left (Just se) -> do
                                          orRetryWithLog tlog
                                          case fromException se of
                                            Just e  -> performSTM tlog (h e >>= cont)
                                            Nothing -> throwIO se

-- Run an STM sub-transaction inside an orElse/catchSTM frame, converting
-- synchronous exceptions (error, div-by-zero, throw, etc.) into Left (Just se)
-- so nested frames unwind cleanly and catchSTM can handle them.
-- RetryException and asynchronous exceptions still propagate out to atomically.
performLeftSafe :: TLOG -> STM a -> IO (Either (Maybe SomeException) a)
performLeftSafe tlog act =
  catch (performLeft tlog act)
        (\ (se :: SomeException) ->
           case fromException se of
             Just RetryException -> throwIO se
             Nothing ->
               case fromException se of
                 Just (_ :: SomeAsyncException) -> throwIO se
                 Nothing -> return (Left (Just se)))

performLeft :: TLOG -> STM a -> IO (Either (Maybe SomeException) a)
performLeft tlog act =
  case act of
    Return a -> return (Right a)
    Retry    -> return (Left Nothing)
    NewTVar x cont -> do
                       tv <- newTVarWithLog tlog x
                       performLeft tlog (cont tv)
    ReadTVar x cont -> do
                        res <- readTVarWithLog tlog x
                        performLeft tlog (cont res)
    WriteTVar v x cont -> do
                           writeTVarWithLog tlog v x
                           performLeft tlog cont
    OrElse act1 act2 cont -> do
                              orElseWithLog tlog
                              resl <- performLeftSafe tlog act1
                              case resl of
                                Right a -> do
                                             orCommitWithLog tlog
                                             performLeft tlog (cont a)
                                Left Nothing -> do
                                             orRetryWithLog tlog
                                             performLeft tlog (act2 >>= cont)
                                Left (Just se) -> do
                                             orRetryWithLog tlog
                                             return (Left (Just se))
    Throw e -> return (Left (Just (toException e)))
    Catch act1 h cont -> do
                           orElseWithLog tlog
                           resl <- performLeftSafe tlog act1
                           case resl of
                             Right a -> do
                                          orCommitWithLog tlog
                                          performLeft tlog (cont a)
                             Left Nothing -> do
                                          orRetryWithLog tlog
                                          return (Left Nothing)
                             Left (Just se) -> do
                                          orRetryWithLog tlog
                                          case fromException se of
                                            Just e  -> performLeft tlog (h e >>= cont)
                                            Nothing -> return (Left (Just se))


waitForExternalRetry :: IO a
waitForExternalRetry = do
  x <- newEmptyMVar
  catch (takeMVar x >> error "waitForExternalRetry: impossible")
        (\ BlockedIndefinitelyOnMVar -> throwIO BlockedIndefinitelyOnSTM)
    
