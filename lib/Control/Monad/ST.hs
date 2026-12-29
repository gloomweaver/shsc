{-# LANGUAGE NoImplicitPrelude #-}
module Control.Monad.ST (ST, runST, stToIO, RealWorld) where
import Ghs.Base

data RealWorld
stToIO :: ST RealWorld a -> IO a
stToIO = unsafeSTToIO
