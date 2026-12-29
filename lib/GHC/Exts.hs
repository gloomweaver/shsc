{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NoImplicitPrelude #-}

module GHC.Exts (module GHC.Prim, Int (..), Word (..), Char (..), Double (..), Float (..), isTrue#, unpackCString#, IsString (..), lazy, inline, oneShot, build, sortWith, the) where

import Data.List (sortBy)
import GHC.Prim
import Shsc.Base

lazy, inline :: a -> a
lazy x = x
inline x = x

oneShot :: (a -> b) -> a -> b
oneShot f = f

build :: (forall b. (a -> b -> b) -> b -> b) -> [a]
build g = g (:) []

sortWith :: (Ord b) => (a -> b) -> [a] -> [a]
sortWith f = sortBy (\x y -> f x `compare` f y)

the :: (Eq a) => [a] -> a
the (x : xs)
  | all (x ==) xs = x
  | otherwise = errorWithoutStackTrace "GHC.Exts.the: non-identical list"
the [] = errorWithoutStackTrace "GHC.Exts.the: empty list"
