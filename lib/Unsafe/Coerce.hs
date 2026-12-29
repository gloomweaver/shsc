{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module Unsafe.Coerce (unsafeCoerce) where
import Ghs.Base

unsafeCoerce :: a -> b
unsafeCoerce x = unsafeCoerce# x
