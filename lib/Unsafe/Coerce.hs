{-# LANGUAGE NoImplicitPrelude, MagicHash #-}
module Unsafe.Coerce (unsafeCoerce) where
import Hs2.Base

unsafeCoerce :: a -> b
unsafeCoerce x = unsafeCoerce# x
