-- Copyright 2026 Lennart Augustsson
-- See LICENSE file for full license.
module System.Environment.Blank(
  getArgs,
  getProgName,
  withArgs,
  getEnv,
  getEnvDefault,
  getEnvironment,
  setEnv,
  unsetEnv,
  getExecutablePath,
  ) where
import qualified Prelude(); import MiniPrelude
import Control.Exception(throwIO)
import Data.Maybe(fromMaybe)
import Foreign.C.Error(throwErrnoIfMinus1_)
import Foreign.C.String(CString, withCAString)
import System.Environment(getArgs, getProgName, withArgs, lookupEnv, getEnvironment, unsetEnv, getExecutablePath)
import System.IO.Error(IOErrorType(..), mkIOError)

getEnv :: String -> IO (Maybe String)
getEnv = lookupEnv

getEnvDefault :: String -> String -> IO String
getEnvDefault name fallback = fromMaybe fallback <$> getEnv name

foreign import ccall unsafe "setenv" c_setenv :: CString -> CString -> Int -> IO Int

setEnv :: String -> String -> Bool -> IO ()
setEnv key value overwrite = do
  when (null key || '=' `elem` key) $
    throwIO (mkIOError InvalidArgument "setEnv" Nothing Nothing)
  withCAString key $ \ ckey ->
    withCAString value $ \ cvalue ->
      throwErrnoIfMinus1_ "setenv" $ c_setenv ckey cvalue (if overwrite then 1 else 0)
