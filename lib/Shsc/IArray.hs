{-# LANGUAGE NoImplicitPrelude #-}

-- | The overloaded names of "Data.Array.IArray".
module Shsc.IArray where

import Shsc.Array (IArray, iAccum, iAccumArray, iArray, iAssocs, iAt, iElems, iIndices, iIxmap, iListArray, iUpdate, iaBounds, iaSize)
import Shsc.Base

infixl 9 !, //, !?

-- | Makes an array from its bounds and a list of positions with values.
array :: (IArray a e, Ix i) => (i, i) -> [(i, e)] -> a i e
array = iArray

-- | Makes an array from its bounds and its elements in order.
listArray :: (IArray a e, Ix i) => (i, i) -> [e] -> a i e
listArray = iListArray

genArray :: (IArray a e, Ix i) => (i, i) -> (i -> e) -> a i e
genArray b f = iListArray b (map f (range b))

-- | The element at a position. It fails outside of the bounds. The time does not depend on
-- the size.
(!) :: (IArray a e, Ix i) => a i e -> i -> e
(!) = iAt

(!?) :: (IArray a e, Ix i) => a i e -> i -> Maybe e
arr !? i = if inRange (iaBounds arr) i then Just (iAt arr i) else Nothing

-- | The lowest and the highest position.
bounds :: (IArray a e, Ix i) => a i e -> (i, i)
bounds = iaBounds

-- | All positions in order.
indices :: (IArray a e, Ix i) => a i e -> [i]
indices = iIndices

-- | All elements in order.
elems :: (IArray a e, Ix i) => a i e -> [e]
elems = iElems

-- | All positions with their elements.
assocs :: (IArray a e, Ix i) => a i e -> [(i, e)]
assocs = iAssocs

-- | A copy with some elements replaced. The whole array is copied, so make many changes at
-- once, or in 'ST'.
(//) :: (IArray a e, Ix i) => a i e -> [(i, e)] -> a i e
(//) = iUpdate

-- | A copy with values added to some elements.
accum :: (IArray a e, Ix i) => (e -> x -> e) -> a i e -> [(i, x)] -> a i e
accum = iAccum

-- | Makes an array by adding up what falls on each position, from a first value.
accumArray :: (IArray a e, Ix i) => (e -> x -> e) -> e -> (i, i) -> [(i, x)] -> a i e
accumArray = iAccumArray

-- | An array that takes its elements from other positions of the first one.
ixmap :: (IArray a e, Ix i, Ix j) => (i, i) -> (i -> j) -> a j e -> a i e
ixmap = iIxmap
