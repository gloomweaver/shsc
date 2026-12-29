-- | Variables of the environment that may be empty.
module System.Environment.Blank (getEnv, getEnvDefault, setEnv, unsetEnv, getArgs, getProgName, getExecutablePath, withArgs, withProgName, getEnvironment) where

import Control.Monad (unless)
import Data.Maybe (fromMaybe, isJust)
import Foreign.C
import System.Environment hiding (getEnv, setEnv, unsetEnv)

foreign import ccall "setenv" c_setenv :: CString -> CString -> CInt -> IO CInt

foreign import ccall "unsetenv" c_unsetenv :: CString -> IO CInt

getEnv :: String -> IO (Maybe String)
getEnv = lookupEnv

getEnvDefault :: String -> String -> IO String
getEnvDefault name other = fmap (fromMaybe other) (getEnv name)

-- | Sets a variable. The last argument says whether one that is there is replaced.
setEnv :: String -> String -> Bool -> IO ()
setEnv name value over = do
  there <- isJust <$> getEnv name
  unless (there && not over) $ withCString name $ \n -> withCString value $ \v -> throwErrnoIfMinus1_ "setEnv" (c_setenv n v 1)

unsetEnv :: String -> IO ()
unsetEnv name = withCString name (throwErrnoIfMinus1_ "unsetEnv" . c_unsetenv)
