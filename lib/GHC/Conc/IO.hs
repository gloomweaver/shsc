-- | Threads that wait for time or for files.
module GHC.Conc.IO (ensureIOManagerIsRunning, ioManagerCapabilitiesChanged, interruptIOManager, threadDelay, registerDelay, threadWaitRead, threadWaitWrite, threadWaitReadSTM, threadWaitWriteSTM, closeFdWith) where

import Control.Exception (SomeException, try)
import Foreign.C.Types (CInt (..))
import Shsc.Conc
import System.Posix.Types (Fd (..))

foreign import ccall safe "hs_wait_fd" waitFd :: Int -> Int -> IO ()

foreign import ccall safe "hs_fd_closed" fdClosed :: Int -> IO ()

ensureIOManagerIsRunning, ioManagerCapabilitiesChanged, interruptIOManager :: IO ()
ensureIOManagerIsRunning = return ()
ioManagerCapabilitiesChanged = return ()
interruptIOManager = return ()

-- | A variable that turns `True` after so many microseconds.
registerDelay :: Int -> IO (TVar Bool)
registerDelay n = do
  v <- newTVarIO False
  _ <- forkIO (threadDelay n >> atomically (writeTVar v True))
  return v

-- | Waits until there is something to read. Other threads go on.
threadWaitRead :: Fd -> IO ()
threadWaitRead (Fd fd) = waitFd (fromIntegral fd) 1

-- | Waits until something can be written. Other threads go on.
threadWaitWrite :: Fd -> IO ()
threadWaitWrite (Fd fd) = waitFd (fromIntegral fd) 4

-- | An action of STM that waits until there is something to read, and one that
-- stops watching.
threadWaitReadSTM, threadWaitWriteSTM :: Fd -> IO (STM (), IO ())
threadWaitReadSTM fd = watch (threadWaitRead fd)
threadWaitWriteSTM fd = watch (threadWaitWrite fd)

watch :: IO () -> IO (STM (), IO ())
watch wait = do
  v <- newTVarIO Nothing
  t <- forkIO ((try wait :: IO (Either SomeException ())) >>= atomically . writeTVar v . Just)
  let look = readTVar v >>= maybe retry (either throwSTM return)
  return (look, killThread t)

-- | Closes a file. Threads that wait for it look at it again.
closeFdWith :: (Fd -> IO ()) -> Fd -> IO ()
closeFdWith close fd@(Fd n) = close fd >> fdClosed (fromIntegral n)
