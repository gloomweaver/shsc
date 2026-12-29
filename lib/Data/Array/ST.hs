{-# LANGUAGE NoImplicitPrelude #-}
module Data.Array.ST (STArray, STUArray, runSTArray, runSTUArray, ST, runST, MArray(getBounds, newArray, newArray_), Ix(range, index, inRange, rangeSize), newListArray, newGenArray, readArray, writeArray, modifyArray, modifyArray', mapArray, getElems, getAssocs, freeze, thaw) where
import Hs2.Base
import Hs2.Array hiding (array, listArray, accumArray, (!), bounds, indices, elems, assocs, (//), accum, ixmap)
import Hs2.IArray
