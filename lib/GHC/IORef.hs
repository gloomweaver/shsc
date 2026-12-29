{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE NoImplicitPrelude #-}

module GHC.IORef (IORef (..), newIORef, readIORef, writeIORef, atomicModifyIORef, atomicModifyIORef', atomicModifyIORef'_, atomicModifyIORef2, atomicModifyIORef2Lazy, atomicModifyIORefLazy_, atomicModifyIORefP, atomicSwapIORef) where

import GHC.Prim (atomicModifyMutVar2#, atomicModifyMutVar_#, atomicSwapMutVar#)
import Shsc.Std

atomicModifyIORef2Lazy, atomicModifyIORef2 :: IORef a -> (a -> (a, b)) -> IO (a, (a, b))
atomicModifyIORef2Lazy (IORef (STRef r)) f = IO (\s -> case atomicModifyMutVar2# r f s of (# t, old, res #) -> (# t, (old, res) #))
atomicModifyIORef2 r f = atomicModifyIORef2Lazy r f >>= \x -> case x of (_, (_, _)) -> return x

atomicModifyIORefP :: IORef a -> (a -> (a, b)) -> IO b
atomicModifyIORefP r f = atomicModifyIORef2 r f >>= \(_, (_, b)) -> return b

atomicModifyIORefLazy_, atomicModifyIORef'_ :: IORef a -> (a -> a) -> IO (a, a)
atomicModifyIORefLazy_ (IORef (STRef r)) f = IO (\s -> case atomicModifyMutVar_# r f s of (# t, old, new #) -> (# t, (old, new) #))
atomicModifyIORef'_ r f = atomicModifyIORefLazy_ r f >>= \(old, !new) -> return (old, new)

atomicSwapIORef :: IORef a -> a -> IO a
atomicSwapIORef (IORef (STRef r)) new = IO (atomicSwapMutVar# r new)
