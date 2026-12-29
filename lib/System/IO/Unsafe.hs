{-# LANGUAGE NoImplicitPrelude #-}

module System.IO.Unsafe (unsafePerformIO, unsafeInterleaveIO, unsafeDupablePerformIO, unsafeFixIO) where

import Control.Monad.Fix (mfix)
import Shsc.Base

unsafeDupablePerformIO :: IO a -> a
unsafeDupablePerformIO = unsafePerformIO

unsafeFixIO :: (a -> IO a) -> IO a
unsafeFixIO = mfix
