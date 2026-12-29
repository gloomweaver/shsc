{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}

module GHC.Weak (Weak (..), mkWeak, deRefWeak, finalize, setFinalizerExceptionHandler, getFinalizerExceptionHandler, printToHandleFinalizerExceptionHandler) where

import GHC.Prim
import GHC.Weak.Finalize
import Shsc.Std

data Weak v = Weak (Weak# v)

mkWeak :: k -> v -> Maybe (IO ()) -> IO (Weak v)
mkWeak k v (Just (IO f)) = IO (\s -> case mkWeak# k v f s of (# t, w #) -> (# t, Weak w #))
mkWeak k v Nothing = IO (\s -> case mkWeakNoFinalizer# k v s of (# t, w #) -> (# t, Weak w #))

deRefWeak :: Weak v -> IO (Maybe v)
deRefWeak (Weak w) = IO (\s -> case deRefWeak# w s of (# t, n, v #) -> case n of 0# -> (# t, Nothing #); _ -> (# t, Just v #))

finalize :: Weak v -> IO ()
finalize (Weak w) = IO (\s -> case finalizeWeak# w s of (# t, n, f #) -> case n of 0# -> (# t, () #); _ -> case f t of (# u, _ #) -> (# u, () #))
