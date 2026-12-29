{-# LANGUAGE NoImplicitPrelude #-}
module Control.Monad.ST (ST, runST, stToIO, RealWorld) where
import Hs2.Base

data RealWorld
stToIO :: ST RealWorld a -> IO a
stToIO = unsafeSTToIO
