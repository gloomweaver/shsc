{-# LANGUAGE NoImplicitPrelude #-}

-- | Passing on a type without a value.
module Data.Proxy (Proxy (..), asProxyTypeOf, KProxy (..)) where

import Shsc.Base

data KProxy t = KProxy

-- | The first argument, with the type that the second stands for.
asProxyTypeOf :: a -> proxy a -> a
asProxyTypeOf = const
