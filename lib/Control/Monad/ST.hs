{-# LANGUAGE NoImplicitPrelude #-}

module Control.Monad.ST (ST, runST, fixST, stToIO, RealWorld) where

import Control.Monad.Fix (mfix)
import Shsc.Base

data RealWorld

stToIO :: ST RealWorld a -> IO a
stToIO = unsafeSTToIO

fixST :: (a -> ST s a) -> ST s a
fixST = mfix
