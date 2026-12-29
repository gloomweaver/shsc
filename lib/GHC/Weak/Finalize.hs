{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}

module GHC.Weak.Finalize (setFinalizerExceptionHandler, getFinalizerExceptionHandler, printToHandleFinalizerExceptionHandler) where

import Shsc.Base

handler :: IORef (SomeException -> IO ())
handler = unsafePerformIO (newIORef (printToHandleFinalizerExceptionHandler stderr))
{-# NOINLINE handler #-}

setFinalizerExceptionHandler :: (SomeException -> IO ()) -> IO ()
setFinalizerExceptionHandler = writeIORef handler

getFinalizerExceptionHandler :: IO (SomeException -> IO ())
getFinalizerExceptionHandler = readIORef handler

printToHandleFinalizerExceptionHandler :: Handle -> SomeException -> IO ()
printToHandleFinalizerExceptionHandler h se = hPutStrLn h ("Exception during weak pointer finalization (ignored): " ++ displayException se)
