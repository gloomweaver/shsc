{-# LANGUAGE NoImplicitPrelude #-}

-- | Rebuilding structures element by element, with effects.
module Data.Traversable (Traversable (..), for, forM, forAccumM, mapAccumL, mapAccumR, mapAccumM, fmapDefault, foldMapDefault) where

import Data.Functor.Const
import Data.Functor.Identity
import Shsc.Base
import Shsc.State

-- | Like 'mapAccumL', where each step has effects.
mapAccumM :: (Monad m, Traversable t) => (s -> a -> m (s, b)) -> s -> t a -> m (s, t b)
mapAccumM f s t = runStateT (traverse (\a -> StateT (\s' -> f s' a)) t) s

-- | Like 'mapAccumM', with the function last.
forAccumM :: (Monad m, Traversable t) => s -> t a -> (s -> a -> m (s, b)) -> m (s, t b)
forAccumM s t f = mapAccumM f s t

-- | An 'fmap' made from 'traverse', for instances of your own.
fmapDefault :: (Traversable t) => (a -> b) -> t a -> t b
fmapDefault f = runIdentity . traverse (Identity . f)

-- | A 'foldMap' made from 'traverse', for instances of your own.
foldMapDefault :: (Traversable t, Monoid m) => (a -> m) -> t a -> m
foldMapDefault f = getConst . traverse (Const . f)
