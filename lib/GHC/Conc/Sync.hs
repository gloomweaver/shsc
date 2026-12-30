module GHC.Conc.Sync
  ( module Shsc.Conc,
    numCapabilities,
    getNumProcessors,
    labelThread,
    getNumCapabilities,
    setNumCapabilities,
    forkOn,
    threadCapability,
    fromThreadId,
    showThreadId,
    withMVar,
    modifyMVar_,
    getUncaughtExceptionHandler,
    setUncaughtExceptionHandler,
    sharedCAF,
  )
where

import Control.Concurrent
import Control.Exception (mask_)
import Data.Word (Word64)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.StablePtr (castPtrToStablePtr, castStablePtrToPtr, deRefStablePtr, freeStablePtr, newStablePtr)
import GHC.Exception (SomeException)
import Shsc.Base (readIORef, uncaughtHandler, writeIORef)
import Shsc.Conc (BlockReason (..), STM (..), TVar (..), ThreadId (..), ThreadStatus (..), atomically, catchSTM, forkIO, forkIOWithUnmask, killThread, myThreadId, newTVar, newTVarIO, orElse, readTVar, readTVarIO, retry, threadDelay, threadStatus, throwSTM, throwTo, unsafeIOToSTM, writeTVar, yield)

-- | The thread's number.
fromThreadId :: ThreadId -> Word64
fromThreadId t = read (drop 9 (show t))

showThreadId :: ThreadId -> String
showThreadId = show

numCapabilities :: Int
numCapabilities = 1

getNumProcessors :: IO Int
getNumProcessors = return 1

labelThread :: ThreadId -> String -> IO ()
labelThread _ _ = return ()

-- | What is done with an exception that nothing catches. At first it is shown on
-- 'System.IO.stderr'.
getUncaughtExceptionHandler :: IO (SomeException -> IO ())
getUncaughtExceptionHandler = readIORef uncaughtHandler

setUncaughtExceptionHandler :: (SomeException -> IO ()) -> IO ()
setUncaughtExceptionHandler = writeIORef uncaughtHandler

-- | One value for the whole program, even if several copies of a library are in it: the
-- function puts a pointer to the value in a place in C, unless there is one already, and
-- gives what is there.
sharedCAF :: a -> (Ptr a -> IO (Ptr a)) -> IO a
sharedCAF a getOrSet = mask_ $ do
  mine <- newStablePtr a
  let p = castPtr (castStablePtrToPtr mine)
  q <- getOrSet p
  if p == q
    then return a
    else do
      freeStablePtr mine
      deRefStablePtr (castPtrToStablePtr (castPtr q))
