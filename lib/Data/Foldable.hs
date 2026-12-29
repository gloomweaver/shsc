{-# LANGUAGE NoImplicitPrelude #-}

-- | Going through the elements of a structure.
module Data.Foldable (Foldable (..), foldrM, foldlM, traverse_, for_, sequenceA_, asum, mapM_, forM_, sequence_, msum, concat, concatMap, and, or, any, all, maximumBy, minimumBy, notElem, find) where

import Shsc.Base

-- | A fold from the right where each step has effects.
foldrM :: (Foldable t, Monad m) => (a -> b -> m b) -> b -> t a -> m b
foldrM f z0 xs = foldl (\k x z -> f x z >>= k) return xs z0

-- | A fold from the left where each step has effects. The same as 'foldM'.
foldlM :: (Foldable t, Monad m) => (b -> a -> m b) -> b -> t a -> m b
foldlM = foldM
