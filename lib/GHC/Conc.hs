module GHC.Conc
  ( module Shsc.Conc,
    numCapabilities,
    getNumProcessors,
    labelThread,
    getNumCapabilities,
    setNumCapabilities,
    forkOn,
    threadCapability,
    forkOnWithUnmask,
    mkWeakThreadId,
    childHandler,
    reportError,
    par,
    pseq,
    registerDelay,
    ensureIOManagerIsRunning,
    ioManagerCapabilitiesChanged,
    threadWaitRead,
    threadWaitWrite,
    threadWaitReadSTM,
    threadWaitWriteSTM,
    closeFdWith,
    Signal,
    HandlerFun,
    setHandler,
    runHandlers,
    enableAllocationLimit,
    disableAllocationLimit,
    getAllocationCounter,
    setAllocationCounter,
    withMVar,
    getUncaughtExceptionHandler,
    setUncaughtExceptionHandler,
  )
where

import Control.Concurrent
import Control.Exception (SomeException)
import Data.Int (Int64)
import GHC.Conc.IO
import GHC.Conc.Signal
import GHC.Conc.Sync (getUncaughtExceptionHandler, setUncaughtExceptionHandler)
import Shsc.Conc (BlockReason (..), STM (..), TVar (..), ThreadId (..), ThreadStatus (..), atomically, catchSTM, childHandler, forkIO, forkIOWithUnmask, killThread, myThreadId, newTVar, newTVarIO, orElse, readTVar, readTVarIO, retry, threadDelay, threadStatus, throwSTM, throwTo, unsafeIOToSTM, writeTVar, yield)

numCapabilities :: Int
numCapabilities = 1

getNumProcessors :: IO Int
getNumProcessors = return 1

labelThread :: ThreadId -> String -> IO ()
labelThread _ _ = return ()

-- | Shows an exception that nothing caught, like `forkIO` does.
reportError :: SomeException -> IO ()
reportError = childHandler

infixr 0 `par`, `pseq`

-- | Here `par a b` is just @b@: threads share one processor.
par :: a -> b -> b
par _ b = b

pseq :: a -> b -> b
pseq = seq

-- Allocation is not limited or counted for each thread.
enableAllocationLimit, disableAllocationLimit :: IO ()
enableAllocationLimit = return ()
disableAllocationLimit = return ()

getAllocationCounter :: IO Int64
getAllocationCounter = return 0

setAllocationCounter :: Int64 -> IO ()
setAllocationCounter _ = return ()
