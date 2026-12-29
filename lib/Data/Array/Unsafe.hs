{-# LANGUAGE NoImplicitPrelude #-}
module Data.Array.Unsafe (unsafeFreeze, unsafeThaw) where
import Ghs.Base
import Ghs.Array hiding (array, listArray, accumArray, (!), bounds, indices, elems, assocs, (//), accum, ixmap)
import Ghs.IArray
