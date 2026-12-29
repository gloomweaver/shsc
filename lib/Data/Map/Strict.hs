-- | The same maps with values evaluated before they are stored.
module Data.Map.Strict
  ( Map,
    empty,
    singleton,
    null,
    size,
    lookup,
    member,
    notMember,
    findWithDefault,
    (!),
    (!?),
    insert,
    insertWith,
    insertWithKey,
    insertLookupWithKey,
    delete,
    adjust,
    adjustWithKey,
    update,
    updateWithKey,
    updateLookupWithKey,
    alter,
    alterF,
    deleteFindMin,
    deleteFindMax,
    split,
    splitLookup,
    union,
    unionWith,
    unionWithKey,
    unions,
    unionsWith,
    difference,
    (\\),
    differenceWith,
    intersection,
    intersectionWith,
    intersectionWithKey,
    mergeWithKey,
    disjoint,
    isSubmapOf,
    isSubmapOfBy,
    isProperSubmapOf,
    map,
    mapWithKey,
    traverseWithKey,
    mapAccum,
    mapAccumWithKey,
    mapKeys,
    mapKeysWith,
    mapKeysMonotonic,
    foldr,
    foldr',
    foldl,
    foldl',
    foldrWithKey,
    foldrWithKey',
    foldlWithKey,
    foldlWithKey',
    foldMapWithKey,
    elems,
    keys,
    assocs,
    toList,
    toAscList,
    toDescList,
    keysSet,
    fromSet,
    restrictKeys,
    withoutKeys,
    fromList,
    fromListWith,
    fromListWithKey,
    fromAscList,
    fromDescList,
    fromAscListWith,
    fromAscListWithKey,
    fromDistinctAscList,
    fromDistinctDescList,
    filter,
    filterWithKey,
    partition,
    partitionWithKey,
    mapMaybe,
    mapMaybeWithKey,
    mapEither,
    mapEitherWithKey,
    takeWhileAntitone,
    dropWhileAntitone,
    spanAntitone,
    lookupMin,
    lookupMax,
    findMin,
    findMax,
    deleteMin,
    deleteMax,
    minView,
    maxView,
    minViewWithKey,
    maxViewWithKey,
    updateMin,
    updateMax,
    lookupLT,
    lookupGT,
    lookupLE,
    lookupGE,
    elemAt,
    lookupIndex,
    findIndex,
    deleteAt,
    take,
    drop,
    splitAt,
    valid,
  )
where

import qualified Data.Set as S
import Shsc.Map hiding
  ( adjust,
    adjustWithKey,
    alter,
    alterF,
    findWithDefault,
    fromAscList,
    fromAscListWith,
    fromDescList,
    fromDistinctAscList,
    fromList,
    fromListWith,
    fromListWithKey,
    fromSet,
    insert,
    insertLookupWithKey,
    insertWith,
    insertWithKey,
    intersectionWith,
    intersectionWithKey,
    map,
    mapMaybe,
    mapMaybeWithKey,
    mapWithKey,
    singleton,
    unionWith,
    unionWithKey,
    unionsWith,
    update,
    updateWithKey,
  )
import qualified Shsc.Map as L
import Prelude hiding (drop, filter, foldl, foldl', foldr, lookup, map, null, splitAt, take)
import qualified Prelude as P

singleton :: k -> a -> Map k a
singleton k !x = L.singleton k x

insert :: (Ord k) => k -> a -> Map k a -> Map k a
insert k !x = L.insert k x

insertWith :: (Ord k) => (a -> a -> a) -> k -> a -> Map k a -> Map k a
insertWith f = insertWithKey (\_ x y -> f x y)

insertWithKey :: (Ord k) => (k -> a -> a -> a) -> k -> a -> Map k a -> Map k a
insertWithKey f !k x = go
  where
    go Tip = singleton k x
    go (Bin n ky y l r) = case compare k ky of
      LT -> L.balance ky y (go l) r
      GT -> L.balance ky y l (go r)
      EQ -> let !x' = f k x y in Bin n k x' l r

insertLookupWithKey :: (Ord k) => (k -> a -> a -> a) -> k -> a -> Map k a -> (Maybe a, Map k a)
insertLookupWithKey f k x m = let !m' = insertWithKey f k x m in (L.lookup k m, m')

findWithDefault :: (Ord k) => a -> k -> Map k a -> a
findWithDefault !d k m = L.findWithDefault d k m

adjust :: (Ord k) => (a -> a) -> k -> Map k a -> Map k a
adjust f = adjustWithKey (\_ x -> f x)

adjustWithKey :: (Ord k) => (k -> a -> a) -> k -> Map k a -> Map k a
adjustWithKey f !k = go
  where
    go Tip = Tip
    go (Bin n kx x l r) = case compare k kx of
      LT -> Bin n kx x (go l) r
      GT -> Bin n kx x l (go r)
      EQ -> let !x' = f kx x in Bin n kx x' l r

alter :: (Ord k) => (Maybe a -> Maybe a) -> k -> Map k a -> Map k a
alter f = L.alter (\m -> case f m of Just !x -> Just x; Nothing -> Nothing)

alterF :: (Ord k, Functor f) => (Maybe a -> f (Maybe a)) -> k -> Map k a -> f (Map k a)
alterF f k m = fmap (maybe (L.delete k m) (\x -> insert k x m)) (f (L.lookup k m))

update :: (Ord k) => (a -> Maybe a) -> k -> Map k a -> Map k a
update f = alter (>>= f)

updateWithKey :: (Ord k) => (k -> a -> Maybe a) -> k -> Map k a -> Map k a
updateWithKey f k = alter (>>= f k) k

unionWith :: (Ord k) => (a -> a -> a) -> Map k a -> Map k a -> Map k a
unionWith f = unionWithKey (\_ x y -> f x y)

unionWithKey :: (Ord k) => (k -> a -> a -> a) -> Map k a -> Map k a -> Map k a
unionWithKey _ t1 Tip = t1
unionWithKey _ Tip t2 = t2
unionWithKey f (Bin _ k x l r) t2 =
  let (l2, mb, r2) = L.splitLookup k t2; !x' = case mb of Nothing -> x; Just y -> f k x y
   in L.link k x' (unionWithKey f l l2) (unionWithKey f r r2)

unionsWith :: (Foldable f, Ord k) => (a -> a -> a) -> f (Map k a) -> Map k a
unionsWith f = P.foldl' (unionWith f) L.empty

intersectionWith :: (Ord k) => (a -> b -> c) -> Map k a -> Map k b -> Map k c
intersectionWith f a b = map id (L.intersectionWith f a b)

intersectionWithKey :: (Ord k) => (k -> a -> b -> c) -> Map k a -> Map k b -> Map k c
intersectionWithKey f a b = map id (L.intersectionWithKey f a b)

map :: (a -> b) -> Map k a -> Map k b
map f = mapWithKey (\_ x -> f x)

mapWithKey :: (k -> a -> b) -> Map k a -> Map k b
mapWithKey _ Tip = Tip
mapWithKey f (Bin n k x l r) = let !x' = f k x in Bin n k x' (mapWithKey f l) (mapWithKey f r)

mapMaybe :: (a -> Maybe b) -> Map k a -> Map k b
mapMaybe f = mapMaybeWithKey (\_ x -> f x)

mapMaybeWithKey :: (k -> a -> Maybe b) -> Map k a -> Map k b
mapMaybeWithKey f = L.mapMaybeWithKey (\k x -> case f k x of Just !y -> Just y; Nothing -> Nothing)

fromSet :: (k -> a) -> S.Set k -> Map k a
fromSet f s = map id (L.fromSet f s)

fromList :: (Ord k) => [(k, a)] -> Map k a
fromList = P.foldl' (\m (k, x) -> insert k x m) Tip

fromListWith :: (Ord k) => (a -> a -> a) -> [(k, a)] -> Map k a
fromListWith f = P.foldl' (\t (k, x) -> insertWith f k x t) Tip

fromListWithKey :: (Ord k) => (k -> a -> a -> a) -> [(k, a)] -> Map k a
fromListWithKey f = P.foldl' (\t (k, x) -> insertWithKey f k x t) Tip

fromAscList, fromDescList :: (Eq k) => [(k, a)] -> Map k a
fromAscList xs = map id (L.fromAscList xs)
fromDescList xs = map id (L.fromDescList xs)

fromAscListWith :: (Eq k) => (a -> a -> a) -> [(k, a)] -> Map k a
fromAscListWith f xs = map id (L.fromAscListWith f xs)

fromDistinctAscList :: [(k, a)] -> Map k a
fromDistinctAscList xs = map id (L.fromDistinctAscList xs)
