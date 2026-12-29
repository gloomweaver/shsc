{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Unsafe.Coerce (unsafeCoerce) where

import Shsc.Base

unsafeCoerce :: a -> b
unsafeCoerce x = unsafeCoerce# x
