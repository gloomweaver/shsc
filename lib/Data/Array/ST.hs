{-# LANGUAGE NoImplicitPrelude #-}
module Data.Array.ST (STArray, STUArray, runSTArray, runSTUArray, MArray(getBounds, newArray, newArray_), Ix(range, index, inRange, rangeSize), newListArray, newGenArray, readArray, writeArray, modifyArray, modifyArray', mapArray, getElems, getAssocs, freeze, thaw) where
import Shc.Base
import Shc.Array hiding (array, listArray, accumArray, (!), bounds, indices, elems, assocs, (//), accum, ixmap)
import Shc.IArray
