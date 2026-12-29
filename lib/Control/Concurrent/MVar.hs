-- | Places for a value that threads share and wait on.
module Control.Concurrent.MVar
  ( mkWeakMVar,
    MVar,
    newEmptyMVar,
    newMVar,
    takeMVar,
    putMVar,
    readMVar,
    swapMVar,
    tryTakeMVar,
    tryPutMVar,
    isEmptyMVar,
    withMVar,
    withMVarMasked,
    modifyMVar_,
    modifyMVar,
    modifyMVarMasked_,
    modifyMVarMasked,
    tryReadMVar,
  )
where

import GHC.Weak (Weak, mkWeak)
import Shsc.Conc

-- | A weak pointer to an 'MVar', with an action for when it is no longer used.
mkWeakMVar :: MVar a -> IO () -> IO (Weak (MVar a))
mkWeakMVar m f = mkWeak m m (Just f)
