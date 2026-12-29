-- | Locks on files, for programs that share them.
module GHC.IO.Handle.Lock (FileLockingNotSupported (..), LockMode (..), hLock, hTryLock, hUnlock) where

import Control.Exception (Exception)
import GHC.IO.Handle (Handle)
import Shsc.IO (LockMode (..), hLock, hTryLock, hUnlock)

-- | Thrown where files cannot be locked.
data FileLockingNotSupported = FileLockingNotSupported deriving (Show)

instance Exception FileLockingNotSupported
