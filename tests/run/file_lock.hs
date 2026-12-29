module Main where

import GHC.IO.Handle.Lock
import System.IO

-- The lock itself needs a second program to show.
main :: IO ()
main = do
  hTryLock stdin SharedLock >>= print
  hUnlock stdin
  hLock stdin SharedLock >> hUnlock stdin
  print FileLockingNotSupported
