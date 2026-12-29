{-# LANGUAGE NoImplicitPrelude #-}
module Data.Array.Unsafe (unsafeFreeze, unsafeThaw) where
import Hs2.Base
import Hs2.Array hiding (array, listArray, accumArray, (!), bounds, indices, elems, assocs, (//), accum, ixmap)
import Hs2.IArray
