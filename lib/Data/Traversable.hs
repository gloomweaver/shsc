{-# LANGUAGE NoImplicitPrelude #-}

module Data.Traversable (Traversable (..), for, forM, forAccumM, mapAccumL, mapAccumR, mapAccumM, fmapDefault, foldMapDefault) where

import Data.Functor.Const
import Data.Functor.Identity
import Shsc.Base
import Shsc.State

mapAccumM :: (Monad m, Traversable t) => (s -> a -> m (s, b)) -> s -> t a -> m (s, t b)
mapAccumM f s t = runStateT (traverse (\a -> StateT (\s' -> f s' a)) t) s

forAccumM :: (Monad m, Traversable t) => s -> t a -> (s -> a -> m (s, b)) -> m (s, t b)
forAccumM s t f = mapAccumM f s t

fmapDefault :: (Traversable t) => (a -> b) -> t a -> t b
fmapDefault f = runIdentity . traverse (Identity . f)

foldMapDefault :: (Traversable t, Monoid m) => (a -> m) -> t a -> m
foldMapDefault f = getConst . traverse (Const . f)
