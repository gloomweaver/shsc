{-# LANGUAGE NoImplicitPrelude #-}
module Data.Proxy (Proxy(..), asProxyTypeOf) where
import Hs2.Base

asProxyTypeOf :: a -> proxy a -> a
asProxyTypeOf = const
