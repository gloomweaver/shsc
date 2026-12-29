{-# LANGUAGE NoImplicitPrelude #-}
module Data.Array.Base (UArray, STArray, STUArray, IOArray, IOUArray, IArray, Array, Ix(range, index, inRange, rangeSize), array, listArray, genArray, accumArray, (!), (!?), bounds, indices, elems, assocs, (//), accum, amap, ixmap, MArray(..), newListArray, newGenArray, readArray, writeArray, modifyArray, modifyArray', mapArray, getElems, getAssocs, freeze, thaw, unsafeFreeze, unsafeThaw, unsafeAt) where
import Hs2.Base
import Hs2.Array hiding (array, listArray, accumArray, (!), bounds, indices, elems, assocs, (//), accum, ixmap)
import Hs2.IArray
