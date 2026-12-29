-- | Threads. They are light, so thousands of them are fine. The program ends when the main
-- thread ends, whatever the others are doing; use an 'MVar' to wait for them.
module Control.Concurrent
  ( ThreadId,
    myThreadId,
    forkIO,
    forkFinally,
    forkIOWithUnmask,
    killThread,
    throwTo,
    forkOn,
    forkOnWithUnmask,
    getNumCapabilities,
    setNumCapabilities,
    threadCapability,
    yield,
    threadDelay,
    threadWaitRead,
    threadWaitWrite,
    threadWaitReadSTM,
    threadWaitWriteSTM,
    module Control.Concurrent.MVar,
    module Control.Concurrent.Chan,
    module Control.Concurrent.QSem,
    module Control.Concurrent.QSemN,
    rtsSupportsBoundThreads,
    forkOS,
    forkOSWithUnmask,
    isCurrentThreadBound,
    runInBoundThread,
    runInUnboundThread,
    mkWeakThreadId,
  )
where

import Control.Concurrent.Chan
import Control.Concurrent.MVar
import Control.Concurrent.QSem
import Control.Concurrent.QSemN
import GHC.Conc.IO (threadWaitRead, threadWaitReadSTM, threadWaitWrite, threadWaitWriteSTM)
import Shsc.Conc
import System.Mem.Weak

-- | Starts a thread, like 'forkIO'. The number of the processor is not used.
forkOn :: Int -> IO () -> IO ThreadId
forkOn _ = forkIO

forkOnWithUnmask :: Int -> ((forall a. IO a -> IO a) -> IO ()) -> IO ThreadId
forkOnWithUnmask _ io = forkIOWithUnmask io

-- | Starts a thread, like 'forkIO'.
forkOS :: IO () -> IO ThreadId
forkOS = forkIO

forkOSWithUnmask :: ((forall a. IO a -> IO a) -> IO ()) -> IO ThreadId
forkOSWithUnmask io = forkIOWithUnmask io

-- | How many threads can run at the same time.
getNumCapabilities :: IO Int
getNumCapabilities = return 1

setNumCapabilities :: Int -> IO ()
setNumCapabilities _ = return ()

threadCapability :: ThreadId -> IO (Int, Bool)
threadCapability _ = return (0, False)

rtsSupportsBoundThreads :: Bool
rtsSupportsBoundThreads = False

isCurrentThreadBound :: IO Bool
isCurrentThreadBound = return False

runInBoundThread, runInUnboundThread :: IO a -> IO a
runInBoundThread io = io
runInUnboundThread io = io

mkWeakThreadId :: ThreadId -> IO (Weak ThreadId)
mkWeakThreadId t = mkWeakPtr t Nothing
