{-# LANGUAGE NoImplicitPrelude #-}
module Data.Proxy (Proxy(..), asProxyTypeOf) where
import Shc.Base

asProxyTypeOf :: a -> proxy a -> a
asProxyTypeOf = const
