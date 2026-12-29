{-# LANGUAGE NoImplicitPrelude #-}
module Data.Array.Unsafe (unsafeFreeze, unsafeThaw) where
import Shc.Base
import Shc.Array hiding (array, listArray, accumArray, (!), bounds, indices, elems, assocs, (//), accum, ixmap)
import Shc.IArray
