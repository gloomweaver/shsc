-- | Handles for files and descriptors.
module GHC.IO.Handle.FD (stdin, stdout, stderr, openFile, openBinaryFile, openFileBlocking, withFile, withBinaryFile, withFileBlocking, fdToHandle, fdToHandle', mkHandleFromFD, handleToFd) where

import Foreign.C.Types (CInt)
import GHC.IO.StdHandles
import Shsc.Handle
import System.IO (Handle)
import System.Posix.Internals (fdGetMode)

-- | A handle for an open descriptor, for what it was opened for.
fdToHandle :: CInt -> IO Handle
fdToHandle d = fdGetMode d >>= \mode -> fdToHandle' d Nothing False ("<fd:" ++ show d ++ ">") mode False
