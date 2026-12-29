{-# LANGUAGE NoImplicitPrelude #-}

module Data.Array.Unsafe (unsafeFreeze, unsafeThaw) where

import Shsc.Array hiding (accum, accumArray, array, assocs, bounds, elems, indices, ixmap, listArray, (!), (//))
import Shsc.Base
import Shsc.IArray
