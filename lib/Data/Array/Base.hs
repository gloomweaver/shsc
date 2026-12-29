{-# LANGUAGE NoImplicitPrelude #-}

module Data.Array.Base (UArray, STArray, STUArray, IOArray, IOUArray, IArray, Array, Ix (range, index, inRange, rangeSize), array, listArray, genArray, accumArray, (!), (!?), bounds, indices, elems, assocs, (//), accum, amap, ixmap, MArray (..), newListArray, newGenArray, readArray, writeArray, modifyArray, modifyArray', mapArray, getElems, getAssocs, freeze, thaw, unsafeFreeze, unsafeThaw, unsafeAt, unsafeNewArray_) where

import Shsc.Array hiding (accum, accumArray, array, assocs, bounds, elems, indices, ixmap, listArray, (!), (//))
import Shsc.Base
import Shsc.IArray

unsafeNewArray_ :: (MArray a e m, Ix i) => (i, i) -> m (a i e)
unsafeNewArray_ = newArray_
