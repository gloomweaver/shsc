{-# LANGUAGE NoImplicitPrelude #-}
module Data.Proxy (Proxy(..), asProxyTypeOf) where
import Ghs.Base

asProxyTypeOf :: a -> proxy a -> a
asProxyTypeOf = const
