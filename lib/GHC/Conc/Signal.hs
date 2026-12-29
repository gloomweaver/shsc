-- | Handlers of signals. The package @unix@ installs them.
module GHC.Conc.Signal (Signal, HandlerFun, setHandler, runHandlers, runHandlersPtr) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar
import Control.Exception (mask_)
import Control.Monad (void, when)
import Data.Dynamic (Dynamic)
import qualified Data.Map as M
import Data.Word (Word8)
import Foreign.C.Types (CInt, CSize)
import Foreign.ForeignPtr
import Foreign.Marshal.Alloc (allocaBytes, finalizerFree)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr
import Foreign.Storable (peek)
import GHC.Conc.IO (threadWaitRead)
import System.IO.Unsafe (unsafePerformIO)

type Signal = CInt

-- | A handler gets the @siginfo_t@ of C.
type HandlerFun = ForeignPtr Word8 -> IO ()

-- The handlers, and whether a thread waits for signals already.
handlers :: MVar (Bool, M.Map Signal (HandlerFun, Dynamic))
handlers = unsafePerformIO (newMVar (False, M.empty))
{-# NOINLINE handlers #-}

foreign import ccall unsafe "hs_signal_pipe" signalPipe :: IO Int

foreign import ccall unsafe "hs_signal_size" signalSize :: Int

foreign import ccall unsafe "read" c_read :: CInt -> Ptr Word8 -> CSize -> IO Int

-- | Sets or removes the handler of a signal and gives the one before.
setHandler :: Signal -> Maybe (HandlerFun, Dynamic) -> IO (Maybe (HandlerFun, Dynamic))
setHandler sig h = mask_ $ modifyMVar handlers $ \(on, m) -> do
  let start = not on && maybe False (const True) h
  when start (signalPipe >>= void . forkIO . listen . fromIntegral)
  return ((on || start, M.alter (const h) sig m), M.lookup sig m)

listen :: CInt -> IO ()
listen fd = threadWaitRead (fromIntegral fd) >> allocaBytes signalSize get >> listen fd
  where
    get p = do
      n <- c_read fd p (fromIntegral signalSize)
      when (n == signalSize) $ do
        sig <- peek (castPtr p) :: IO Int
        let size = signalSize - 8
        info <- mallocForeignPtrBytes size
        withForeignPtr info (\q -> copyBytes q (p `plusPtr` 8) size)
        runHandlers info (fromIntegral sig)

-- | Runs the handler of a signal in a thread of its own.
runHandlers :: ForeignPtr Word8 -> Signal -> IO ()
runHandlers info sig = do
  (_, m) <- readMVar handlers
  maybe (return ()) (\(f, _) -> void (forkIO (f info))) (M.lookup sig m)

runHandlersPtr :: Ptr Word8 -> Signal -> IO ()
runHandlersPtr p sig = newForeignPtr finalizerFree p >>= \i -> runHandlers i sig
