{-# LANGUAGE NoImplicitPrelude #-}
module Data.Array.IArray (IArray, Array, Ix(range, index, inRange, rangeSize), array, listArray, genArray, accumArray, (!), (!?), bounds, indices, elems, assocs, (//), accum, amap, ixmap) where
import Shsc.Base
import Shsc.Array hiding (array, listArray, accumArray, (!), bounds, indices, elems, assocs, (//), accum, ixmap)
import Shsc.IArray
