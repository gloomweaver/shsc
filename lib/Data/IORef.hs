{-# LANGUAGE NoImplicitPrelude #-}
module Data.IORef (IORef, newIORef, readIORef, writeIORef, modifyIORef, modifyIORef', atomicModifyIORef, atomicModifyIORef', atomicWriteIORef, mkWeakIORef) where
import Ghs.Base
import System.Mem.Weak

mkWeakIORef :: IORef a -> IO () -> IO (Weak (IORef a))
mkWeakIORef r f = mkWeakPtr r (Just f)
