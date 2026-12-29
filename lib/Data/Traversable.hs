{-# LANGUAGE NoImplicitPrelude #-}
module Data.Traversable (Traversable(..), for, forM, mapAccumL, mapAccumR, fmapDefault, foldMapDefault) where
import Shsc.Base
import Data.List (mapAccumL, mapAccumR)
import Data.Functor.Identity
import Data.Functor.Const

fmapDefault :: Traversable t => (a -> b) -> t a -> t b
fmapDefault f = runIdentity . traverse (Identity . f)
foldMapDefault :: (Traversable t, Monoid m) => (a -> m) -> t a -> m
foldMapDefault f = getConst . traverse (Const . f)
