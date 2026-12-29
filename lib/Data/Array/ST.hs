{-# LANGUAGE NoImplicitPrelude #-}

module Data.Array.ST (STArray, STUArray, runSTArray, runSTUArray, MArray (getBounds, newArray, newArray_), Ix (range, index, inRange, rangeSize), newListArray, newGenArray, readArray, writeArray, modifyArray, modifyArray', mapArray, getElems, getAssocs, freeze, thaw) where

import Shsc.Array hiding (accum, accumArray, array, assocs, bounds, elems, indices, ixmap, listArray, (!), (//))
import Shsc.Base
import Shsc.IArray
