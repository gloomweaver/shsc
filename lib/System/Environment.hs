{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}

module System.Environment (getArgs, getProgName, executablePath, getExecutablePath, withArgs, withProgName, getEnv, lookupEnv, getEnvironment, setEnv, unsetEnv) where

import Foreign.C.Error (throwErrnoIfMinus1_)
import Foreign.C.String
import Foreign.C.Types
import Shsc.Base
import Shsc.Foreign

foreign import ccall "getenv" c_getenv :: CString -> IO CString

foreign import ccall "setenv" c_setenv :: CString -> CString -> CInt -> IO CInt

foreign import ccall "unsetenv" c_unsetenv :: CString -> IO CInt

foreign import ccall "hs_exe_path" c_exe :: IO CString

foreign import prim "c:hs_environ" environ# :: Int# -> World# -> Ret# Addr#

withArgs :: [String] -> IO a -> IO a
withArgs as = change (\(_, n) -> (Just as, n))

withProgName :: String -> IO a -> IO a
withProgName n = change (\(as, _) -> (as, Just n))

change :: ((Maybe [String], Maybe String) -> (Maybe [String], Maybe String)) -> IO a -> IO a
change f io = readIORef givenArgs >>= \old -> bracket_ (writeIORef givenArgs (f old)) (writeIORef givenArgs old) io

lookupEnv :: String -> IO (Maybe String)
lookupEnv n = withCString n (\p -> c_getenv p >>= \r -> if r == nullPtr then return Nothing else fmap Just (peekCString r))

getEnv :: String -> IO String
getEnv n = lookupEnv n >>= maybe (ioError (IOError Nothing NoSuchThing "getEnv" "no environment variable" Nothing (Just n))) return

getEnvironment :: IO [(String, String)]
getEnvironment = go 0
  where
    go i@(I# k) =
      IO (\w -> case environ# k w of Ret# a -> Ret# (Ptr a)) >>= \p ->
        if p == nullPtr then return [] else peekCString p >>= \s -> fmap (split s :) (go (i + 1))
    split s = case break (== '=') s of
      (n, _ : v) -> (n, v)
      (n, []) -> (n, "")

setEnv :: String -> String -> IO ()
setEnv key0 value0
  | null key = bad "Invalid argument"
  | '=' `elem` key = bad "Invalid argument"
  | null value = unsetEnv key
  | otherwise = withCString key (\k -> withCString value (\v -> throwErrnoIfMinus1_ "setEnv" (c_setenv k v 1)))
  where
    key = takeWhile (/= '\0') key0
    value = takeWhile (/= '\0') value0
    bad m = ioError (IOError Nothing InvalidArgument "setEnv" m Nothing Nothing)

unsetEnv :: String -> IO ()
unsetEnv key = withCString key (throwErrnoIfMinus1_ "unsetEnv" . c_unsetenv)

getExecutablePath :: IO FilePath
getExecutablePath = c_exe >>= peekCString

executablePath :: Maybe (IO (Maybe FilePath))
executablePath = Just (fmap Just getExecutablePath)
