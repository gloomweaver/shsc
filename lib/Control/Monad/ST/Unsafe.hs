{-# LANGUAGE NoImplicitPrelude #-}

module Control.Monad.ST.Unsafe (unsafeIOToST, unsafeSTToIO, unsafeInterleaveST) where

import Shsc.Base

unsafeInterleaveST :: ST s a -> ST s a
unsafeInterleaveST m = unsafeIOToST (unsafeInterleaveIO (unsafeSTToIO m))
