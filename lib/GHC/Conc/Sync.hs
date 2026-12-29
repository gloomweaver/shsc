module GHC.Conc.Sync
  ( module Shsc.Conc, numCapabilities, getNumProcessors, labelThread, getNumCapabilities, setNumCapabilities, forkOn, threadCapability
  ) where
import Control.Concurrent
import Shsc.Conc (ThreadId, ThreadStatus(..), BlockReason(..), forkIO, forkIOWithUnmask, myThreadId, killThread, throwTo, yield, threadDelay, threadStatus, STM, TVar, atomically, retry, orElse, throwSTM, catchSTM, unsafeIOToSTM, newTVar, newTVarIO, readTVar, readTVarIO, writeTVar)

numCapabilities :: Int
numCapabilities = 1
getNumProcessors :: IO Int
getNumProcessors = return 1
labelThread :: ThreadId -> String -> IO ()
labelThread _ _ = return ()
