{-# LANGUAGE NoImplicitPrelude #-}

module Data.Proxy (Proxy (..), asProxyTypeOf, KProxy (..)) where

import Shsc.Base

data KProxy t = KProxy

asProxyTypeOf :: a -> proxy a -> a
asProxyTypeOf = const
