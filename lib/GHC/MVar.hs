{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}

module GHC.MVar (MVar (..), newMVar, newEmptyMVar, readMVar, takeMVar, putMVar, tryTakeMVar, tryPutMVar, tryReadMVar, isEmptyMVar, addMVarFinalizer) where

import Control.Concurrent.MVar (mkWeakMVar)
import Shsc.Base
import Shsc.Conc

addMVarFinalizer :: MVar a -> IO () -> IO ()
addMVarFinalizer m f = mkWeakMVar m f >> return ()
