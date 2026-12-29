{-# LANGUAGE NoImplicitPrelude #-}

module Control.Monad.ST (ST, runST, stToIO, RealWorld) where

import Shsc.Base

data RealWorld

stToIO :: ST RealWorld a -> IO a
stToIO = unsafeSTToIO
