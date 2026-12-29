{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Functions that GHC's optimizer treats specially. Ours does not have to.
module GHC.Magic (inline, noinline, noinlineConstraint, lazy, oneShot, runRW#, dataToTag#) where

import GHC.Prim

inline, noinline, noinlineConstraint, lazy :: a -> a
inline x = x
noinline x = x
noinlineConstraint x = x
lazy x = x

oneShot :: (a -> b) -> a -> b
oneShot f = f

runRW# :: (State# RealWorld -> o) -> o
runRW# f = f realWorld#
{-# NOINLINE runRW# #-}
