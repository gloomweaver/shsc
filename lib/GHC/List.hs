{-# LANGUAGE MagicHash #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE NoImplicitPrelude #-}

module GHC.List (module L, List, lookup, errorEmptyList, badHead, foldr', and, or, any, all, elem, notElem, concat, concatMap, foldr, foldl, foldl', foldr1, foldl1, foldl1', sum, product, maximum, minimum, null, length, build, augment) where

import Data.List (foldl1')
import Data.List as L (break, cycle, drop, dropWhile, filter, head, init, iterate, iterate', last, lookup, map, repeat, replicate, reverse, scanl, scanl', scanl1, scanr, scanr1, span, splitAt, tail, take, takeWhile, uncons, unsnoc, unzip, unzip3, zip, zip3, zipWith, zipWith3, (!!), (!?), (++))
import GHC.Types (List)
import Shsc.Base

errorEmptyList :: String -> a
errorEmptyList = emptyListError

badHead :: a
badHead = emptyListError "head"

build :: (forall b. (a -> b -> b) -> b -> b) -> [a]
build g = g (:) []

augment :: (forall b. (a -> b -> b) -> b -> b) -> [a] -> [a]
augment g xs = g (:) xs
