{-# LANGUAGE NoImplicitPrelude #-}
module Data.Array.Unsafe (unsafeFreeze, unsafeThaw) where
import Shsc.Base
import Shsc.Array hiding (array, listArray, accumArray, (!), bounds, indices, elems, assocs, (//), accum, ixmap)
import Shsc.IArray
