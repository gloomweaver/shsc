{-# LANGUAGE NoImplicitPrelude #-}

module System.IO.Unsafe (unsafePerformIO, unsafeInterleaveIO, unsafeDupablePerformIO) where

import Shsc.Base

unsafeDupablePerformIO :: IO a -> a
unsafeDupablePerformIO = unsafePerformIO
