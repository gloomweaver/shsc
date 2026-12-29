module Data.IntMap.Strict
  ( IntMap, Key, empty, singleton, null, size, lookup, member, notMember, findWithDefault, (!), (!?), insert,
  insertWith, insertWithKey, insertLookupWithKey, delete, adjust, adjustWithKey, update, updateWithKey,
  updateLookupWithKey, alter, alterF, deleteFindMin, deleteFindMax, split, splitLookup, union, unionWith,
  unionWithKey, unions, unionsWith, difference, (\\), differenceWith, intersection, intersectionWith,
  intersectionWithKey, mergeWithKey, disjoint, isSubmapOf, isSubmapOfBy, isProperSubmapOf, map, mapWithKey,
  traverseWithKey, mapAccum, mapAccumWithKey, mapKeys, mapKeysWith, mapKeysMonotonic, foldr, foldr', foldl, foldl',
  foldrWithKey, foldrWithKey', foldlWithKey, foldlWithKey', foldMapWithKey, elems, keys, assocs, toList, toAscList,
  toDescList, keysSet, fromSet, restrictKeys, withoutKeys, fromList, fromListWith, fromListWithKey, fromAscList,
  fromDescList, fromAscListWith, fromAscListWithKey, fromDistinctAscList, fromDistinctDescList, filter,
  filterWithKey, partition, partitionWithKey, mapMaybe, mapMaybeWithKey, mapEither, mapEitherWithKey,
  takeWhileAntitone, dropWhileAntitone, spanAntitone, lookupMin, lookupMax, findMin, findMax, deleteMin, deleteMax,
  minView, maxView, minViewWithKey, maxViewWithKey, updateMin, updateMax, lookupLT, lookupGT, lookupLE, lookupGE,
  elemAt, lookupIndex, findIndex, deleteAt, take, drop, splitAt
  ) where
import Prelude (Int)
import Data.Map.Strict

-- | Int keys share the implementation of "Data.Map".
type IntMap = Map Int
type Key = Int
