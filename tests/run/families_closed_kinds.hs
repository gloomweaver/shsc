{-# LANGUAGE GHC2021 #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

module Main where

import Data.Coerce
import Data.Kind
import GHC.Exts (IsList (..))

type Ix1 = Int

type family LI ix e :: Type where
  LI Ix1 e = e
  LI ix e = [e]

type family El ix e :: Type where
  El Ix1 e = e
  El ix e = L ix e

newtype L ix e = L [El ix e]

instance (Coercible (El ix e) (LI ix e)) => IsList (L ix e) where
  type Item (L ix e) = LI ix e
  fromList = coerce
  toList = coerce

class (IsList (L ix e)) => Rag ix e where rag :: L ix e -> Int

instance Rag Ix1 e where rag = length . toList

main :: IO ()
main = print (rag (fromList "abc" :: L Int Char))
