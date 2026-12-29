-- | The standard handles, and opening files.
module GHC.IO.StdHandles (stdin, stdout, stderr, openFile, openBinaryFile, openFileBlocking, withFile, withBinaryFile, withFileBlocking) where

import System.IO

-- | Like 'openFile', and waits for the other end of a pipe.
openFileBlocking :: FilePath -> IOMode -> IO Handle
openFileBlocking = openFile

withFileBlocking :: FilePath -> IOMode -> (Handle -> IO r) -> IO r
withFileBlocking = withFile
