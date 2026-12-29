module Control.Concurrent.MVar
  ( MVar,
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

import Shsc.Conc
