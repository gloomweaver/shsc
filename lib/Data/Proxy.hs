{-# LANGUAGE NoImplicitPrelude #-}

module Data.Proxy (Proxy (..), asProxyTypeOf) where

import Shsc.Base

asProxyTypeOf :: a -> proxy a -> a
asProxyTypeOf = const
