{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module Unsafe.Coerce (unsafeCoerce) where
import Shsc.Base

unsafeCoerce :: a -> b
unsafeCoerce x = unsafeCoerce# x
