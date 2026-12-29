{-# LANGUAGE NoImplicitPrelude #-}

-- | The overloaded names of "Data.Array.IArray".
module Shsc.IArray where

import Shsc.Array (IArray, iAccum, iAccumArray, iArray, iAssocs, iAt, iElems, iIndices, iIxmap, iListArray, iUpdate, iaBounds, iaSize)
import Shsc.Base

infixl 9 !, //, !?

array :: (IArray a e, Ix i) => (i, i) -> [(i, e)] -> a i e
array = iArray

listArray :: (IArray a e, Ix i) => (i, i) -> [e] -> a i e
listArray = iListArray

genArray :: (IArray a e, Ix i) => (i, i) -> (i -> e) -> a i e
genArray b f = iListArray b (map f (range b))

(!) :: (IArray a e, Ix i) => a i e -> i -> e
(!) = iAt

(!?) :: (IArray a e, Ix i) => a i e -> i -> Maybe e
arr !? i = if inRange (iaBounds arr) i then Just (iAt arr i) else Nothing

bounds :: (IArray a e, Ix i) => a i e -> (i, i)
bounds = iaBounds

indices :: (IArray a e, Ix i) => a i e -> [i]
indices = iIndices

elems :: (IArray a e, Ix i) => a i e -> [e]
elems = iElems

assocs :: (IArray a e, Ix i) => a i e -> [(i, e)]
assocs = iAssocs

(//) :: (IArray a e, Ix i) => a i e -> [(i, e)] -> a i e
(//) = iUpdate

accum :: (IArray a e, Ix i) => (e -> x -> e) -> a i e -> [(i, x)] -> a i e
accum = iAccum

accumArray :: (IArray a e, Ix i) => (e -> x -> e) -> e -> (i, i) -> [(i, x)] -> a i e
accumArray = iAccumArray

ixmap :: (IArray a e, Ix i, Ix j) => (i, i) -> (i -> j) -> a j e -> a i e
ixmap = iIxmap
