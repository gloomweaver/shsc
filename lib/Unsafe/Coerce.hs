{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module Unsafe.Coerce (unsafeCoerce) where
import Shc.Base

unsafeCoerce :: a -> b
unsafeCoerce x = unsafeCoerce# x
