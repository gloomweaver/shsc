{-# LANGUAGE NoImplicitPrelude #-}

module Data.Array.Unboxed (UArray, IArray, Array, Ix (range, index, inRange, rangeSize), array, listArray, genArray, accumArray, (!), (!?), bounds, indices, elems, assocs, (//), accum, amap, ixmap) where

import Shsc.Array hiding (accum, accumArray, array, assocs, bounds, elems, indices, ixmap, listArray, (!), (//))
import Shsc.Base
import Shsc.IArray
