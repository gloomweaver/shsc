-- | Handles for files and descriptors.
module GHC.IO.Handle.FD (stdin, stdout, stderr, openFile, openBinaryFile, openFileBlocking, withFile, withBinaryFile, withFileBlocking, fdToHandle, fdToHandle', mkHandleFromFD, handleToFd) where

import GHC.IO.StdHandles
import Shsc.Handle
import System.IO (Handle, IOMode (..))

-- | A handle for an open descriptor, for reading and writing.
fdToHandle :: FD -> IO Handle
fdToHandle d = fdToHandle' (fdFD d) Nothing False ("<fd:" ++ show d ++ ">") ReadWriteMode False
