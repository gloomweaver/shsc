{-# LANGUAGE NoImplicitPrelude #-}

module Data.Traversable (Traversable (..), for, forM, mapAccumL, mapAccumR, fmapDefault, foldMapDefault) where

import Data.Functor.Const
import Data.Functor.Identity
import Data.List (mapAccumL, mapAccumR)
import Shsc.Base

fmapDefault :: (Traversable t) => (a -> b) -> t a -> t b
fmapDefault f = runIdentity . traverse (Identity . f)

foldMapDefault :: (Traversable t, Monoid m) => (a -> m) -> t a -> m
foldMapDefault f = getConst . traverse (Const . f)
