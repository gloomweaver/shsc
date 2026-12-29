{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}

module GHC.ST (ST (..), STret (..), STRep, runST, liftST, unsafeInterleaveST, unsafeDupableInterleaveST, unsafeIOToST, unsafeSTToIO) where

import Control.Monad.ST.Unsafe
import GHC.Prim (State#)
import Shsc.Std

type STRep s a = State# s -> (# State# s, a #)

data STret s a = STret (State# s) a

liftST :: ST s a -> State# s -> STret s a
liftST (ST m) = \s -> case m s of (# t, r #) -> STret t r
