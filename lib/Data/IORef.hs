{-# LANGUAGE NoImplicitPrelude #-}

-- | Variables in 'IO'. For variables that several threads wait on, use an 'MVar'.
module Data.IORef (IORef, newIORef, readIORef, writeIORef, modifyIORef, modifyIORef', atomicModifyIORef, atomicModifyIORef', atomicWriteIORef, mkWeakIORef) where

import Shsc.Base
import System.Mem.Weak

-- | A weak pointer to a variable, which does not keep it alive.
mkWeakIORef :: IORef a -> IO () -> IO (Weak (IORef a))
mkWeakIORef r f = mkWeakPtr r (Just f)
