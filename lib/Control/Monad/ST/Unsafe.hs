{-# LANGUAGE NoImplicitPrelude #-}
module Control.Monad.ST.Unsafe (unsafeIOToST, unsafeSTToIO, unsafeInterleaveST) where
import Hs2.Base

unsafeInterleaveST :: ST s a -> ST s a
unsafeInterleaveST m = unsafeIOToST (unsafeInterleaveIO (unsafeSTToIO m))
