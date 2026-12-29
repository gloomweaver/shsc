{-# LANGUAGE NoImplicitPrelude #-}

module Control.Monad.ST.Unsafe (unsafeIOToST, unsafeSTToIO, unsafeInterleaveST, unsafeDupableInterleaveST) where

import Shsc.Base

unsafeInterleaveST, unsafeDupableInterleaveST :: ST s a -> ST s a
unsafeInterleaveST m = unsafeIOToST (unsafeInterleaveIO (unsafeSTToIO m))
unsafeDupableInterleaveST = unsafeInterleaveST
