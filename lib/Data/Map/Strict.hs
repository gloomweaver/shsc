-- | Maps whose values are evaluated before they are stored. This is the better choice for
-- counters, sums and other small values. The type is the same as that of "Data.Map".
--
-- > import Data.Map.Strict (Map)
-- > import qualified Data.Map.Strict as Map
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

-- | A map with one entry, whose value is evaluated.
singleton :: k -> a -> Map k a
singleton k !x = L.singleton k x

-- | Adds an entry, whose value is evaluated. A value that was there for this key is replaced.
insert :: (Ord k) => k -> a -> Map k a -> Map k a
insert k !x = L.insert k x

-- | Adds an entry, or combines the new value with the one that is there, and evaluates the
-- result. The function gets the /new/ value first.
--
-- >>> foldr (\c -> Strict.insertWith (+) c 1) Strict.empty "banana"
-- fromList [('a',3),('b',1),('n',2)]
insertWith :: (Ord k) => (a -> a -> a) -> k -> a -> Map k a -> Map k a
insertWith f = insertWithKey (\_ x y -> f x y)

-- | Like 'insertWith', and the function also gets the key.
insertWithKey :: (Ord k) => (k -> a -> a -> a) -> k -> a -> Map k a -> Map k a
insertWithKey f !k x = go
  where
    go Tip = singleton k x
    go (Bin n ky y l r) = case compare k ky of
      LT -> L.balance ky y (go l) r
      GT -> L.balance ky y l (go r)
      EQ -> let !x' = f k x y in Bin n k x' l r

-- | Like 'insertWithKey', and also gives the value that was there before.
insertLookupWithKey :: (Ord k) => (k -> a -> a -> a) -> k -> a -> Map k a -> (Maybe a, Map k a)
insertLookupWithKey f k x m = let !m' = insertWithKey f k x m in (L.lookup k m, m')

-- | The value for a key, or the given one if there is none.
findWithDefault :: (Ord k) => a -> k -> Map k a -> a
findWithDefault !d k m = L.findWithDefault d k m

-- | Changes the value for a key, if there is one, and evaluates it.
adjust :: (Ord k) => (a -> a) -> k -> Map k a -> Map k a
adjust f = adjustWithKey (\_ x -> f x)

-- | Like 'adjust', and the function also gets the key.
adjustWithKey :: (Ord k) => (k -> a -> a) -> k -> Map k a -> Map k a
adjustWithKey f !k = go
  where
    go Tip = Tip
    go (Bin n kx x l r) = case compare k kx of
      LT -> Bin n kx x (go l) r
      GT -> Bin n kx x l (go r)
      EQ -> let !x' = f kx x in Bin n kx x' l r

-- | Changes, adds or removes the entry for a key. The function sees whether there is one and
-- says whether there should be one. A new value is evaluated.
alter :: (Ord k) => (Maybe a -> Maybe a) -> k -> Map k a -> Map k a
alter f = L.alter (\m -> case f m of Just !x -> Just x; Nothing -> Nothing)

-- | Like 'alter' for a function with effects.
alterF :: (Ord k, Functor f) => (Maybe a -> f (Maybe a)) -> k -> Map k a -> f (Map k a)
alterF f k m = fmap (maybe (L.delete k m) (\x -> insert k x m)) (f (L.lookup k m))

-- | Changes the value for a key and evaluates it, or removes the entry if the function gives
-- 'Nothing'.
update :: (Ord k) => (a -> Maybe a) -> k -> Map k a -> Map k a
update f = alter (>>= f)

-- | Like 'update', and the function also gets the key.
updateWithKey :: (Ord k) => (k -> a -> Maybe a) -> k -> Map k a -> Map k a
updateWithKey f k = alter (>>= f k) k

-- | All entries of both maps. The values of a key that is in both are combined and evaluated.
unionWith :: (Ord k) => (a -> a -> a) -> Map k a -> Map k a -> Map k a
unionWith f = unionWithKey (\_ x y -> f x y)

-- | Like 'unionWith', and the function also gets the key.
unionWithKey :: (Ord k) => (k -> a -> a -> a) -> Map k a -> Map k a -> Map k a
unionWithKey _ t1 Tip = t1
unionWithKey _ Tip t2 = t2
unionWithKey f (Bin _ k x l r) t2 =
  let (l2, mb, r2) = L.splitLookup k t2; !x' = case mb of Nothing -> x; Just y -> f k x y
   in L.link k x' (unionWithKey f l l2) (unionWithKey f r r2)

-- | All entries of several maps. The values of a key that is in several are combined and
-- evaluated.
unionsWith :: (Foldable f, Ord k) => (a -> a -> a) -> f (Map k a) -> Map k a
unionsWith f = P.foldl' (unionWith f) L.empty

-- | The keys that are in both maps, with the values combined and evaluated.
intersectionWith :: (Ord k) => (a -> b -> c) -> Map k a -> Map k b -> Map k c
intersectionWith f a b = map id (L.intersectionWith f a b)

-- | Like 'intersectionWith', and the function also gets the key.
intersectionWithKey :: (Ord k) => (k -> a -> b -> c) -> Map k a -> Map k b -> Map k c
intersectionWithKey f a b = map id (L.intersectionWithKey f a b)

-- | Applies a function to every value and evaluates the results.
map :: (a -> b) -> Map k a -> Map k b
map f = mapWithKey (\_ x -> f x)

-- | Applies a function to every key and value, and evaluates the new values.
mapWithKey :: (k -> a -> b) -> Map k a -> Map k b
mapWithKey _ Tip = Tip
mapWithKey f (Bin n k x l r) = let !x' = f k x in Bin n k x' (mapWithKey f l) (mapWithKey f r)

-- | Applies a function to every value and keeps the results that are there, evaluated.
mapMaybe :: (a -> Maybe b) -> Map k a -> Map k b
mapMaybe f = mapMaybeWithKey (\_ x -> f x)

-- | Like 'mapMaybe', and the function also gets the key.
mapMaybeWithKey :: (k -> a -> Maybe b) -> Map k a -> Map k b
mapMaybeWithKey f = L.mapMaybeWithKey (\k x -> case f k x of Just !y -> Just y; Nothing -> Nothing)

-- | A map with these keys, whose values are computed from them and evaluated.
fromSet :: (k -> a) -> S.Set k -> Map k a
fromSet f s = map id (L.fromSet f s)

-- | Makes a map from entries in any order, and evaluates the values. If a key comes several
-- times, the last one counts.
fromList :: (Ord k) => [(k, a)] -> Map k a
fromList = go Tip
  where
    go !m [] = m
    go m ((k, x) : ys) = go (insert k x m) ys

-- | Makes a map, combines the values of equal keys and evaluates them. This counts things:
--
-- >>> Strict.fromListWith (+) [(c, 1) | c <- "banana"]
-- fromList [('a',3),('b',1),('n',2)]
fromListWith :: (Ord k) => (a -> a -> a) -> [(k, a)] -> Map k a
fromListWith f = fromListWithKey (\_ x y -> f x y)

-- | Like 'fromListWith', and the function also gets the key.
fromListWithKey :: (Ord k) => (k -> a -> a -> a) -> [(k, a)] -> Map k a
fromListWithKey f = go Tip
  where
    go !m [] = m
    go m ((k, x) : ys) = go (insertWithKey f k x m) ys

-- | Like 'fromAscList', for keys from the largest to the smallest.
fromDescList :: (Eq k) => [(k, a)] -> Map k a
-- | Like 'fromList', but faster. The keys must be sorted, which is not checked.
fromAscList :: (Eq k) => [(k, a)] -> Map k a
fromAscList xs = map id (L.fromAscList xs)
fromDescList xs = map id (L.fromDescList xs)

-- | Like 'fromListWith', but faster. The keys must be sorted, which is not checked.
fromAscListWith :: (Eq k) => (a -> a -> a) -> [(k, a)] -> Map k a
fromAscListWith f xs = map id (L.fromAscListWith f xs)

-- | The fastest way to make a map. The keys must be sorted and all different, which is not
-- checked.
fromDistinctAscList :: [(k, a)] -> Map k a
fromDistinctAscList xs = map id (L.fromDistinctAscList xs)
