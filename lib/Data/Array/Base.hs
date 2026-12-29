{-# LANGUAGE NoImplicitPrelude #-}
module Data.Array.Base (UArray, STArray, STUArray, IOArray, IOUArray, IArray, Array, Ix(range, index, inRange, rangeSize), array, listArray, genArray, accumArray, (!), (!?), bounds, indices, elems, assocs, (//), accum, amap, ixmap, MArray(..), newListArray, newGenArray, readArray, writeArray, modifyArray, modifyArray', mapArray, getElems, getAssocs, freeze, thaw, unsafeFreeze, unsafeThaw, unsafeAt, unsafeNewArray_) where
import Ghs.Base
import Ghs.Array hiding (array, listArray, accumArray, (!), bounds, indices, elems, assocs, (//), accum, ixmap)
import Ghs.IArray

unsafeNewArray_ :: (MArray a e m, Ix i) => (i, i) -> m (a i e)
unsafeNewArray_ = newArray_
