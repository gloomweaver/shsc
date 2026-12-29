{-# LANGUAGE NoImplicitPrelude #-}
module System.IO.Unsafe (unsafePerformIO, unsafeInterleaveIO, unsafeDupablePerformIO) where
import Ghs.Base

unsafeDupablePerformIO :: IO a -> a
unsafeDupablePerformIO = unsafePerformIO
