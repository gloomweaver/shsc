module Data.IntSet
  ( IntSet, Key, empty, singleton, fromList, fromAscList, fromDistinctAscList, fromDescList, insert, delete, member, notMember
  , null, size, isSubsetOf, isProperSubsetOf, disjoint, union, unions, difference, (\\), intersection, cartesianProduct, powerSet
  , filter, partition, split, splitMember, map, mapMonotonic, foldr, foldl, foldr', foldl', fold
  , lookupMin, lookupMax, findMin, findMax, deleteMin, deleteMax, minView, maxView, deleteFindMin, deleteFindMax
  , elems, toList, toAscList, toDescList, lookupLT, lookupGT, lookupLE, lookupGE, elemAt, findIndex, lookupIndex, take, drop, splitAt
  , takeWhileAntitone, dropWhileAntitone, alterF
  ) where
import Prelude (Int)
import Data.Set

type IntSet = Set Int
type Key = Int
