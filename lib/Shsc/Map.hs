-- | Maps as size-balanced trees. The lazy and strict modules share this type.
module Shsc.Map where

import qualified Data.Foldable as F
import Data.Functor.Identity
import qualified Data.List as L
import qualified Data.Set as S
import Prelude hiding (drop, filter, foldl, foldl', foldr, lookup, map, null, splitAt, take)
import qualified Prelude as P

infixl 9 !, !?, \\

-- | A map from keys to values, sorted by key. Looking up, inserting and deleting take a
-- time that grows with the logarithm of the size, so they are fast for large maps too.
-- Nothing is changed in place: each function gives a new map that shares most of the old
-- one.
data Map k a = Bin !Int !k a !(Map k a) !(Map k a) | Tip

instance (Eq k, Eq a) => Eq (Map k a) where a == b = size a == size b && toAscList a == toAscList b

instance (Ord k, Ord a) => Ord (Map k a) where compare a b = compare (toAscList a) (toAscList b)

instance (Show k, Show a) => Show (Map k a) where showsPrec p m = showParen (p > 10) (showString "fromList " . shows (toAscList m))

instance (Ord k, Read k, Read a) => Read (Map k a) where
  readsPrec d = readParen (d > 10) (\r -> [(fromList xs, t) | ("fromList", s) <- lex r, (xs, t) <- readsPrec 11 s])

instance (Ord k) => Semigroup (Map k a) where (<>) = union

instance (Ord k) => Monoid (Map k a) where mempty = Tip

instance Functor (Map k) where fmap = map

instance Foldable (Map k) where
  foldr = foldr
  foldl = foldl
  foldl' = foldl'
  foldMap f = foldMapWithKey (\_ x -> f x)
  length = size
  null = null
  toList = elems

instance Traversable (Map k) where traverse f = traverseWithKey (\_ x -> f x)

-- | A map without entries.
empty :: Map k a
empty = Tip

-- | A map with one entry.
singleton :: k -> a -> Map k a
singleton k x = Bin 1 k x Tip Tip

-- | Is the map empty?
null :: Map k a -> Bool
null Tip = True
null _ = False

-- | The number of entries. It is known without counting.
size :: Map k a -> Int
size Tip = 0
size (Bin n _ _ _ _) = n

-- | The value for a key, if there is one.
--
-- >>> Map.lookup 2 (Map.fromList [(1, "one"), (2, "two")])
-- Just "two"
lookup :: (Ord k) => k -> Map k a -> Maybe a
lookup !k = go
  where
    go Tip = Nothing
    go (Bin _ kx x l r) = case compare k kx of LT -> go l; GT -> go r; EQ -> Just x

-- | Is there no entry for this key?
notMember :: (Ord k) => k -> Map k a -> Bool
-- | Is there an entry for this key?
member :: (Ord k) => k -> Map k a -> Bool
member !k = go
  where
    go Tip = False
    go (Bin _ kx _ l r) = case compare k kx of LT -> go l; GT -> go r; EQ -> True
notMember k m = not (member k m)

-- | The value for a key, or the given one if there is none.
--
-- >>> Map.findWithDefault 0 'x' (Map.fromList [('a', 1)])
-- 0
findWithDefault :: (Ord k) => a -> k -> Map k a -> a
findWithDefault d k m = case lookup k m of Nothing -> d; Just x -> x

-- | The value for a key. It fails if there is none; '(!?)' and 'lookup' do not.
(!) :: (Ord k) => Map k a -> k -> a
m ! k = case lookup k m of Just x -> x; Nothing -> error "Map.!: given key is not an element in the map"

-- | The value for a key, if there is one. The map comes first.
(!?) :: (Ord k) => Map k a -> k -> Maybe a
m !? k = lookup k m

bin :: k -> a -> Map k a -> Map k a -> Map k a
bin k x l r = Bin (size l + size r + 1) k x l r

balance :: k -> a -> Map k a -> Map k a -> Map k a
balance k x l r
  | sl + sr <= 1 = Bin (sl + sr + 1) k x l r
  | sr > 3 * sl = rotateL k x l r
  | sl > 3 * sr = rotateR k x l r
  | otherwise = Bin (sl + sr + 1) k x l r
  where
    sl = size l
    sr = size r

rotateL, rotateR :: k -> a -> Map k a -> Map k a -> Map k a
rotateL k x l (Bin _ ky y ly ry)
  | size ly < 2 * size ry = bin ky y (bin k x l ly) ry
  | Bin _ kz z t2 t3 <- ly = bin kz z (bin k x l t2) (bin ky y t3 ry)
rotateL k x l r = bin k x l r
rotateR k x (Bin _ ky y ly ry) r
  | size ry < 2 * size ly = bin ky y ly (bin k x ry r)
  | Bin _ kz z t2 t3 <- ry = bin kz z (bin ky y ly t2) (bin k x t3 r)
rotateR k x l r = bin k x l r

-- | Adds an entry. A value that was there for this key is replaced.
--
-- >>> Map.insert 1 "new" (Map.fromList [(1, "old"), (2, "two")])
-- fromList [(1,"new"),(2,"two")]
insert :: (Ord k) => k -> a -> Map k a -> Map k a
insert !k x = go
  where
    go Tip = singleton k x
    go (Bin n ky y l r) = case compare k ky of
      LT -> balance ky y (go l) r
      GT -> balance ky y l (go r)
      EQ -> Bin n k x l r

-- | Adds an entry, or combines the new value with the one that is there. The function gets
-- the /new/ value first. For counting use the one from "Data.Map.Strict", so that sums do
-- not pile up unevaluated.
--
-- >>> Map.insertWith (++) 'a' "new " (Map.fromList [('a', "old")])
-- fromList [('a',"new old")]
insertWith :: (Ord k) => (a -> a -> a) -> k -> a -> Map k a -> Map k a
insertWith f = insertWithKey (\_ x y -> f x y)

-- | Like 'insertWith', and the function also gets the key.
insertWithKey :: (Ord k) => (k -> a -> a -> a) -> k -> a -> Map k a -> Map k a
insertWithKey f !k x = go
  where
    go Tip = singleton k x
    go (Bin n ky y l r) = case compare k ky of
      LT -> balance ky y (go l) r
      GT -> balance ky y l (go r)
      EQ -> Bin n k (f k x y) l r

-- | Like 'insertWithKey', and also gives the value that was there before.
insertLookupWithKey :: (Ord k) => (k -> a -> a -> a) -> k -> a -> Map k a -> (Maybe a, Map k a)
insertLookupWithKey f k x m = (lookup k m, insertWithKey f k x m)

-- | Removes the entry for a key, if there is one.
delete :: (Ord k) => k -> Map k a -> Map k a
delete !k = go
  where
    go Tip = Tip
    go (Bin _ kx x l r) = case compare k kx of
      LT -> balance kx x (go l) r
      GT -> balance kx x l (go r)
      EQ -> glue l r

-- | Changes the value for a key, if there is one.
--
-- >>> Map.adjust (* 2) 'a' (Map.fromList [('a', 5), ('b', 7)])
-- fromList [('a',10),('b',7)]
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
      EQ -> Bin n kx (f kx x) l r

-- | Changes the value for a key, or removes the entry if the function gives 'Nothing'.
update :: (Ord k) => (a -> Maybe a) -> k -> Map k a -> Map k a
update f = alter (>>= f)

-- | Like 'update', and the function also gets the key.
updateWithKey :: (Ord k) => (k -> a -> Maybe a) -> k -> Map k a -> Map k a
updateWithKey f k = alter (>>= f k) k

-- | Like 'updateWithKey', and also gives the new value, or the old one if the entry was
-- removed.
updateLookupWithKey :: (Ord k) => (k -> a -> Maybe a) -> k -> Map k a -> (Maybe a, Map k a)
updateLookupWithKey f k m = case lookup k m of
  Nothing -> (Nothing, m)
  Just x -> case f k x of Nothing -> (Just x, delete k m); Just y -> (Just y, insert k y m)

-- | Changes, adds or removes the entry for a key. The function sees whether there is one and
-- says whether there should be one.
--
-- >>> let count = Map.alter (Just . maybe 1 (+ 1))
-- >>> count 'a' (count 'b' (count 'a' Map.empty))
-- fromList [('a',2),('b',1)]
alter :: (Ord k) => (Maybe a -> Maybe a) -> k -> Map k a -> Map k a
alter f !k = go
  where
    go Tip = case f Nothing of Nothing -> Tip; Just x -> singleton k x
    go (Bin n kx x l r) = case compare k kx of
      LT -> balance kx x (go l) r
      GT -> balance kx x l (go r)
      EQ -> case f (Just x) of Just x' -> Bin n kx x' l r; Nothing -> glue l r

-- | Like 'alter' for a function with effects.
alterF :: (Ord k, Functor f) => (Maybe a -> f (Maybe a)) -> k -> Map k a -> f (Map k a)
alterF f k m = fmap (maybe (delete k m) (\x -> insert k x m)) (f (lookup k m))

glue :: Map k a -> Map k a -> Map k a
glue Tip r = r
glue l Tip = l
glue l@(Bin sl kx x lx rx) r@(Bin sr ky y ly ry)
  | sl > sr = case maxSure kx x lx rx of View k m l' -> balance k m l' r
  | otherwise = case minSure ky y ly ry of View k m r' -> balance k m l r'

-- An entry and the map without it, which is there at once: no lazy pair keeps
-- the old map.
data View k a = View k a !(Map k a)

-- For the parts of a node.
minSure, maxSure :: k -> a -> Map k a -> Map k a -> View k a
minSure kx x Tip r = View kx x r
minSure kx x (Bin _ ky y ly ry) r = case minSure ky y ly ry of View k m l' -> View k m (balance kx x l' r)
maxSure kx x l Tip = View kx x l
maxSure kx x l (Bin _ ky y ly ry) = case maxSure ky y ly ry of View k m r' -> View k m (balance kx x l r')

-- | The entry with the largest key, and the map without it. It fails for an empty map; see
-- 'maxViewWithKey'.
deleteFindMax :: Map k a -> ((k, a), Map k a)
-- | The entry with the smallest key, and the map without it. It fails for an empty map; see
-- 'minViewWithKey'.
deleteFindMin :: Map k a -> ((k, a), Map k a)
deleteFindMin t = case t of
  Bin _ kx x l r -> case minSure kx x l r of View k m t' -> ((k, m), t')
  Tip -> (error "Map.deleteFindMin: can not return the minimal element of an empty map", Tip)
deleteFindMax t = case t of
  Bin _ kx x l r -> case maxSure kx x l r of View k m t' -> ((k, m), t')
  Tip -> (error "Map.deleteFindMax: can not return the maximal element of an empty map", Tip)

link :: k -> a -> Map k a -> Map k a -> Map k a
link kx x Tip r = insertMin kx x r
link kx x l Tip = insertMax kx x l
link kx x l@(Bin sl ky y ly ry) r@(Bin sr kz z lz rz)
  | 3 * sl < sr = balance kz z (link kx x l lz) rz
  | 3 * sr < sl = balance ky y ly (link kx x ry r)
  | otherwise = bin kx x l r

insertMin, insertMax :: k -> a -> Map k a -> Map k a
insertMin kx x Tip = singleton kx x
insertMin kx x (Bin _ ky y l r) = balance ky y (insertMin kx x l) r
insertMax kx x Tip = singleton kx x
insertMax kx x (Bin _ ky y l r) = balance ky y l (insertMax kx x r)

link2 :: Map k a -> Map k a -> Map k a
link2 Tip r = r
link2 l Tip = l
link2 l@(Bin sl kx x lx rx) r@(Bin sr ky y ly ry)
  | 3 * sl < sr = balance ky y (link2 l ly) ry
  | 3 * sr < sl = balance kx x lx (link2 rx r)
  | otherwise = glue l r

-- | With or without a value in the middle.
linkMaybe :: k -> Maybe a -> Map k a -> Map k a -> Map k a
linkMaybe k (Just x) l r = link k x l r
linkMaybe _ Nothing l r = link2 l r

-- | The entries with smaller keys, and those with larger ones. That for the key itself is
-- dropped.
split :: (Ord k) => k -> Map k a -> (Map k a, Map k a)
split k m = let (l, _, r) = splitLookup k m in (l, r)

-- | Like 'split', and also gives the value for the key itself.
splitLookup :: (Ord k) => k -> Map k a -> (Map k a, Maybe a, Map k a)
splitLookup _ Tip = (Tip, Nothing, Tip)
splitLookup k (Bin _ kx x l r) = case compare k kx of
  LT -> let (lt, z, gt) = splitLookup k l in (lt, z, link kx x gt r)
  GT -> let (lt, z, gt) = splitLookup k r in (link kx x l lt, z, gt)
  EQ -> (l, Just x, r)

-- | All entries of both maps. For a key that is in both, the /first/ map counts.
--
-- >>> Map.union (Map.fromList [(1, 'a'), (2, 'b')]) (Map.fromList [(2, 'x'), (3, 'c')])
-- fromList [(1,'a'),(2,'b'),(3,'c')]
union :: (Ord k) => Map k a -> Map k a -> Map k a
union = unionWith const

-- | All entries of both maps. The values of a key that is in both are combined.
--
-- >>> Map.unionWith (+) (Map.fromList [(1, 10), (2, 20)]) (Map.fromList [(2, 5)])
-- fromList [(1,10),(2,25)]
unionWith :: (Ord k) => (a -> a -> a) -> Map k a -> Map k a -> Map k a
unionWith f = unionWithKey (\_ x y -> f x y)

-- | Like 'unionWith', and the function also gets the key.
unionWithKey :: (Ord k) => (k -> a -> a -> a) -> Map k a -> Map k a -> Map k a
unionWithKey _ t1 Tip = t1
unionWithKey _ Tip t2 = t2
unionWithKey f (Bin _ k x l r) t2 =
  let (l2, mb, r2) = splitLookup k t2
   in link k (case mb of Nothing -> x; Just y -> f k x y) (unionWithKey f l l2) (unionWithKey f r r2)

-- | All entries of several maps. For a key that is in several, the first one counts.
unions :: (Foldable f, Ord k) => f (Map k a) -> Map k a
unions = F.foldl' union empty

-- | All entries of several maps. The values of a key that is in several are combined.
unionsWith :: (Foldable f, Ord k) => (a -> a -> a) -> f (Map k a) -> Map k a
unionsWith f = F.foldl' (unionWith f) empty

-- | The same as 'difference'.
(\\) :: (Ord k) => Map k a -> Map k b -> Map k a
-- | The entries of the first map whose keys are not in the second.
difference :: (Ord k) => Map k a -> Map k b -> Map k a
difference Tip _ = Tip
difference t1 Tip = t1
difference t1 (Bin _ k _ l r) = let (l1, r1) = split k t1 in link2 (difference l1 l) (difference r1 r)
(\\) = difference

-- | Like 'difference', but for a key that is in both the function says what stays.
differenceWith :: (Ord k) => (a -> b -> Maybe a) -> Map k a -> Map k b -> Map k a
differenceWith f = mergeWithKey (\_ x y -> f x y) id (const Tip)

-- | The entries of the first map whose keys are also in the second.
intersection :: (Ord k) => Map k a -> Map k b -> Map k a
intersection = intersectionWith const

-- | The keys that are in both maps, with the values combined.
--
-- >>> Map.intersectionWith (,) (Map.fromList [(1, 'a'), (2, 'b')]) (Map.fromList [(2, "x")])
-- fromList [(2,('b',"x"))]
intersectionWith :: (Ord k) => (a -> b -> c) -> Map k a -> Map k b -> Map k c
intersectionWith f = intersectionWithKey (\_ x y -> f x y)

-- | Like 'intersectionWith', and the function also gets the key.
intersectionWithKey :: (Ord k) => (k -> a -> b -> c) -> Map k a -> Map k b -> Map k c
intersectionWithKey _ Tip _ = Tip
intersectionWithKey _ _ Tip = Tip
intersectionWithKey f (Bin _ k x l r) t2 =
  let (l2, mb, r2) = splitLookup k t2; l' = intersectionWithKey f l l2; r' = intersectionWithKey f r r2
   in linkMaybe k (fmap (f k x) mb) l' r'

-- | Combines two maps in any way: a function for keys that are in both, and one for each
-- part that is only in the first or only in the second. The last two may only drop entries
-- or change values.
mergeWithKey :: (Ord k) => (k -> a -> b -> Maybe c) -> (Map k a -> Map k c) -> (Map k b -> Map k c) -> Map k a -> Map k b -> Map k c
mergeWithKey f g1 g2 = go
  where
    go Tip t2 = g2 t2
    go t1 Tip = g1 t1
    go (Bin _ kx x l1 r1) t2 =
      let (l2, found, r2) = splitLookup kx t2; l' = go l1 l2; r' = go r1 r2
       in case found of
            Nothing -> case g1 (singleton kx x) of Tip -> link2 l' r'; Bin _ _ x' Tip Tip -> link kx x' l' r'; _ -> error "mergeWithKey: Given function only1 does not fulfill required conditions (see documentation)"
            Just x2 -> linkMaybe kx (f kx x x2) l' r'

-- | Do the maps have no key in common?
disjoint :: (Ord k) => Map k a -> Map k b -> Bool
disjoint a b = null (intersection a b)

-- | Are all entries of the first map also in the second, with equal values?
isSubmapOf :: (Ord k, Eq a) => Map k a -> Map k a -> Bool
isSubmapOf = isSubmapOfBy (==)

-- | Like 'isSubmapOf' with a comparison of your own for the values.
isSubmapOfBy :: (Ord k) => (a -> b -> Bool) -> Map k a -> Map k b -> Bool
isSubmapOfBy f a b = size a <= size b && all (\(k, x) -> maybe False (f x) (lookup k b)) (toAscList a)

-- | Like 'isSubmapOf', and the second map has more entries.
isProperSubmapOf :: (Ord k, Eq a) => Map k a -> Map k a -> Bool
isProperSubmapOf a b = size a < size b && isSubmapOf a b

-- | Applies a function to every value.
map :: (a -> b) -> Map k a -> Map k b
map f = go
  where
    go Tip = Tip
    go (Bin n k x l r) = Bin n k (f x) (go l) (go r)

-- | Applies a function to every key and value, to get the new value.
--
-- >>> Map.mapWithKey (\k v -> show k ++ v) (Map.fromList [(1, "a"), (2, "b")])
-- fromList [(1,"1a"),(2,"2b")]
mapWithKey :: (k -> a -> b) -> Map k a -> Map k b
mapWithKey _ Tip = Tip
mapWithKey f (Bin n k x l r) = Bin n k (f k x) (mapWithKey f l) (mapWithKey f r)

-- | Applies a function with effects to every key and value, in the order of the keys.
traverseWithKey :: (Applicative t) => (k -> a -> t b) -> Map k a -> t (Map k b)
traverseWithKey f = go
  where
    go Tip = pure Tip
    go (Bin n k v l r) = (\l' v' r' -> Bin n k v' l' r') <$> go l <*> f k v <*> go r

-- | Goes through the values with a running value, in the order of the keys.
mapAccum :: (a -> b -> (a, c)) -> a -> Map k b -> (a, Map k c)
mapAccum f = mapAccumWithKey (\a _ x -> f a x)

-- | Like 'mapAccum', and the function also gets the key.
mapAccumWithKey :: (a -> k -> b -> (a, c)) -> a -> Map k b -> (a, Map k c)
mapAccumWithKey _ a Tip = (a, Tip)
mapAccumWithKey f a (Bin n k x l r) = let (a1, l') = mapAccumWithKey f a l; (a2, x') = f a1 k x; (a3, r') = mapAccumWithKey f a2 r in (a3, Bin n k x' l' r')

-- | Changes the keys. If several become the same, the value of the largest old key stays.
mapKeys :: (Ord k2) => (k1 -> k2) -> Map k1 a -> Map k2 a
mapKeys f = fromList . foldrWithKey (\k x xs -> (f k, x) : xs) []

-- | Changes the keys. If several become the same, their values are combined.
--
-- >>> Map.mapKeysWith (+) (`div` 10) (Map.fromList [(11, 1), (12, 2), (25, 3)])
-- fromList [(1,3),(2,3)]
mapKeysWith :: (Ord k2) => (a -> a -> a) -> (k1 -> k2) -> Map k1 a -> Map k2 a
mapKeysWith c f = fromListWith c . foldrWithKey (\k x xs -> (f k, x) : xs) []

-- | Like 'mapKeys', but faster. The function must keep the order of the keys, which is not
-- checked; if it does not, the map is broken.
mapKeysMonotonic :: (k1 -> k2) -> Map k1 a -> Map k2 a
mapKeysMonotonic _ Tip = Tip
mapKeysMonotonic f (Bin n k x l r) = Bin n (f k) x (mapKeysMonotonic f l) (mapKeysMonotonic f r)

-- | Like 'foldr', but evaluates each step.
foldr' :: (a -> b -> b) -> b -> Map k a -> b
-- | Combines the values from the right, that is from the largest key.
foldr :: (a -> b -> b) -> b -> Map k a -> b
foldr f = foldrWithKey (\_ x z -> f x z)
foldr' f = foldrWithKey' (\_ x z -> f x z)

-- | Like 'foldl', but evaluates each step. Best for sums and the like.
foldl' :: (b -> a -> b) -> b -> Map k a -> b
-- | Combines the values from the left, that is from the smallest key.
foldl :: (b -> a -> b) -> b -> Map k a -> b
foldl f = foldlWithKey (\z _ x -> f z x)
foldl' f = foldlWithKey' (\z _ x -> f z x)

-- | Like 'foldrWithKey', but evaluates each step.
foldrWithKey' :: (k -> a -> b -> b) -> b -> Map k a -> b
-- | Combines keys and values from the right.
--
-- >>> Map.foldrWithKey (\k v rest -> (k, v) : rest) [] (Map.fromList [(2, 'b'), (1, 'a')])
-- [(1,'a'),(2,'b')]
foldrWithKey :: (k -> a -> b -> b) -> b -> Map k a -> b
foldrWithKey f z = go z
  where
    go z' Tip = z'
    go z' (Bin _ k x l r) = go (f k x (go z' r)) l
foldrWithKey' f z = go z
  where
    go !z' Tip = z'
    go z' (Bin _ k x l r) = let !z'' = go z' r in go (f k x z'') l

-- | Like 'foldlWithKey', but evaluates each step.
foldlWithKey' :: (b -> k -> a -> b) -> b -> Map k a -> b
-- | Combines keys and values from the left.
foldlWithKey :: (b -> k -> a -> b) -> b -> Map k a -> b
foldlWithKey f z = go z
  where
    go z' Tip = z'
    go z' (Bin _ k x l r) = go (f (go z' l) k x) r
foldlWithKey' f z = go z
  where
    go !z' Tip = z'
    go z' (Bin _ k x l r) = let !z'' = go z' l in go (f z'' k x) r

-- | Applies a function to every key and value and joins the results.
foldMapWithKey :: (Monoid m) => (k -> a -> m) -> Map k a -> m
foldMapWithKey f = go
  where
    go Tip = mempty
    go (Bin 1 k v _ _) = f k v
    go (Bin _ k v l r) = go l <> (f k v <> go r)

-- | All values, in the order of their keys.
elems :: Map k a -> [a]
elems = foldr (:) []

-- | All keys, from the smallest to the largest.
keys :: Map k a -> [k]
keys = foldrWithKey (\k _ ks -> k : ks) []

-- | All entries, from the largest key to the smallest.
toDescList :: Map k a -> [(k, a)]
-- | All entries, in the order of their keys. The same as 'toAscList'.
assocs :: Map k a -> [(k, a)]
assocs = toAscList

-- | All entries, in the order of their keys.
--
-- >>> Map.toList (Map.fromList [(2, 'b'), (1, 'a')])
-- [(1,'a'),(2,'b')]
toList :: Map k a -> [(k, a)]
toList = toAscList

-- | All entries, from the smallest key to the largest.
toAscList :: Map k a -> [(k, a)]
toAscList = foldrWithKey (\k x xs -> (k, x) : xs) []

toDescList = foldlWithKey (\xs k x -> (k, x) : xs) []

-- | All keys as a set. This is fast.
keysSet :: Map k a -> S.Set k
keysSet = S.fromDistinctAscList . keys

-- | A map with these keys, whose values are computed from them.
fromSet :: (k -> a) -> S.Set k -> Map k a
fromSet f s = fromDistinctAscList [(k, f k) | k <- S.toAscList s]

-- | Drops the entries whose keys are in the set.
withoutKeys :: (Ord k) => Map k a -> S.Set k -> Map k a
-- | Keeps only the entries whose keys are in the set.
restrictKeys :: (Ord k) => Map k a -> S.Set k -> Map k a
restrictKeys m s = filterWithKey (\k _ -> S.member k s) m
withoutKeys m s = filterWithKey (\k _ -> S.notMember k s) m

-- | Makes a map from entries in any order. If a key comes several times, the last one counts.
--
-- >>> Map.fromList [(2, 'b'), (1, 'a'), (2, 'c')]
-- fromList [(1,'a'),(2,'c')]
fromList :: (Ord k) => [(k, a)] -> Map k a
fromList xs
  | increasing xs = fromDistinctAscList xs
  | otherwise = go Tip xs
  where
    go !m [] = m
    go m ((k, x) : ys) = go (insert k x m) ys
    increasing ((a, _) : r@((b, _) : _)) = a < b && increasing r
    increasing _ = True

-- | Makes a map and combines the values of equal keys. The function gets the /later/ value
-- first, which matters when it joins lists.
--
-- >>> Map.fromListWith (++) [(even n, [n]) | n <- [1 .. 5]]
-- fromList [(False,[5,3,1]),(True,[4,2])]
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
fromAscList = fromAscListWithKey (\_ x _ -> x)
fromDescList = fromDistinctAscList . P.reverse . combineEq (\_ x _ -> x)

-- | Like 'fromListWith', but faster. The keys must be sorted, which is not checked.
fromAscListWith :: (Eq k) => (a -> a -> a) -> [(k, a)] -> Map k a
fromAscListWith f = fromAscListWithKey (\_ x y -> f x y)

-- | Like 'fromListWithKey', but faster. The keys must be sorted, which is not checked.
fromAscListWithKey :: (Eq k) => (k -> a -> a -> a) -> [(k, a)] -> Map k a
fromAscListWithKey f = fromDistinctAscList . combineEq f

combineEq :: (Eq k) => (k -> a -> a -> a) -> [(k, a)] -> [(k, a)]
combineEq f ((k1, x) : (k2, y) : r) | k1 == k2 = combineEq f ((k1, f k1 y x) : r)
combineEq f (p : r) = p : combineEq f r
combineEq _ [] = []

-- | Like 'fromDistinctAscList', for keys from the largest to the smallest.
fromDistinctDescList :: [(k, a)] -> Map k a
fromDistinctDescList = fromDistinctAscList . P.reverse

-- | The fastest way to make a map. The keys must be sorted and all different, which is not
-- checked.
fromDistinctAscList :: [(k, a)] -> Map k a
fromDistinctAscList xs0 = fst (build (length xs0) xs0)
  where
    build 0 xs = (Tip, xs)
    build n xs =
      let nl = n `div` 2
       in case build nl xs of
            (l, (k, x) : xs') -> case build (n - nl - 1) xs' of (r, xs'') -> (bin k x l r, xs'')
            _ -> error "fromDistinctAscList"

-- | Keeps the entries whose values fulfil the condition.
--
-- >>> Map.filter (> 1) (Map.fromList [('a', 1), ('b', 2)])
-- fromList [('b',2)]
filter :: (a -> Bool) -> Map k a -> Map k a
filter p = filterWithKey (\_ x -> p x)

-- | Keeps the entries whose keys and values fulfil the condition.
filterWithKey :: (k -> a -> Bool) -> Map k a -> Map k a
filterWithKey _ Tip = Tip
filterWithKey p (Bin _ k x l r)
  | p k x = link k x (filterWithKey p l) (filterWithKey p r)
  | otherwise = link2 (filterWithKey p l) (filterWithKey p r)

-- | The entries whose values fulfil the condition, and the others.
partition :: (a -> Bool) -> Map k a -> (Map k a, Map k a)
partition p = partitionWithKey (\_ x -> p x)

-- | The entries whose keys and values fulfil the condition, and the others.
partitionWithKey :: (k -> a -> Bool) -> Map k a -> (Map k a, Map k a)
partitionWithKey p m = (filterWithKey p m, filterWithKey (\k x -> not (p k x)) m)

-- | Applies a function to every value and keeps the results that are there.
mapMaybe :: (a -> Maybe b) -> Map k a -> Map k b
mapMaybe f = mapMaybeWithKey (\_ x -> f x)

-- | Like 'mapMaybe', and the function also gets the key.
mapMaybeWithKey :: (k -> a -> Maybe b) -> Map k a -> Map k b
mapMaybeWithKey _ Tip = Tip
mapMaybeWithKey f (Bin _ k x l r) = linkMaybe k (f k x) (mapMaybeWithKey f l) (mapMaybeWithKey f r)

-- | Applies a function to every value and separates 'Left' from 'Right'.
mapEither :: (a -> Either b c) -> Map k a -> (Map k b, Map k c)
mapEither f = mapEitherWithKey (\_ x -> f x)

-- | Like 'mapEither', and the function also gets the key.
mapEitherWithKey :: (k -> a -> Either b c) -> Map k a -> (Map k b, Map k c)
mapEitherWithKey f m = (mapMaybeWithKey (\k x -> either Just (const Nothing) (f k x)) m, mapMaybeWithKey (\k x -> either (const Nothing) Just (f k x)) m)

-- | The entries from the first whose key does not fulfil the condition. See
-- 'takeWhileAntitone' for what the condition must be like.
dropWhileAntitone :: (k -> Bool) -> Map k a -> Map k a
-- | The entries up to the first whose key does not fulfil the condition. The condition must
-- hold for all small keys and for no large ones; then this is much faster than a filter.
takeWhileAntitone :: (k -> Bool) -> Map k a -> Map k a
takeWhileAntitone p = fromDistinctAscList . takeWhile (p . fst) . toAscList
dropWhileAntitone p = fromDistinctAscList . dropWhile (p . fst) . toAscList

-- | Both 'takeWhileAntitone' and 'dropWhileAntitone'.
spanAntitone :: (k -> Bool) -> Map k a -> (Map k a, Map k a)
spanAntitone p m = (takeWhileAntitone p m, dropWhileAntitone p m)

-- | The entry with the largest key, if there is one.
lookupMax :: Map k a -> Maybe (k, a)
-- | The entry with the smallest key, if there is one.
--
-- >>> Map.lookupMin (Map.fromList [(5, 'a'), (3, 'b')])
-- Just (3,'b')
lookupMin :: Map k a -> Maybe (k, a)
lookupMin Tip = Nothing
lookupMin (Bin _ k x Tip _) = Just (k, x)
lookupMin (Bin _ _ _ l _) = lookupMin l
lookupMax Tip = Nothing
lookupMax (Bin _ k x _ Tip) = Just (k, x)
lookupMax (Bin _ _ _ _ r) = lookupMax r

-- | The entry with the largest key. It fails for an empty map; see 'lookupMax'.
findMax :: Map k a -> (k, a)
-- | The entry with the smallest key. It fails for an empty map; see 'lookupMin'.
findMin :: Map k a -> (k, a)
findMin t = maybe (error "Map.findMin: empty map has no minimal element") id (lookupMin t)
findMax t = maybe (error "Map.findMax: empty map has no maximal element") id (lookupMax t)

-- | The map without its largest key. An empty map stays empty.
deleteMax :: Map k a -> Map k a
-- | The map without its smallest key. An empty map stays empty.
deleteMin :: Map k a -> Map k a
deleteMin Tip = Tip
deleteMin t = snd (deleteFindMin t)
deleteMax Tip = Tip
deleteMax t = snd (deleteFindMax t)

-- | The value of the largest key and the rest of the map, or 'Nothing' for an empty one.
maxView :: Map k a -> Maybe (a, Map k a)
-- | The value of the smallest key and the rest of the map, or 'Nothing' for an empty one.
minView :: Map k a -> Maybe (a, Map k a)
minView = fmap (\((_, x), m) -> (x, m)) . minViewWithKey
maxView = fmap (\((_, x), m) -> (x, m)) . maxViewWithKey

-- | The entry with the largest key and the rest of the map, or 'Nothing' for an empty one.
maxViewWithKey :: Map k a -> Maybe ((k, a), Map k a)
-- | The entry with the smallest key and the rest of the map, or 'Nothing' for an empty one.
-- With this a map can serve as a queue with priorities.
minViewWithKey :: Map k a -> Maybe ((k, a), Map k a)
minViewWithKey Tip = Nothing
minViewWithKey t = Just (deleteFindMin t)
maxViewWithKey Tip = Nothing
maxViewWithKey t = Just (deleteFindMax t)

-- | Changes the value of the largest key, or removes the entry for 'Nothing'.
updateMax :: (a -> Maybe a) -> Map k a -> Map k a
-- | Changes the value of the smallest key, or removes the entry for 'Nothing'.
updateMin :: (a -> Maybe a) -> Map k a -> Map k a
updateMin f m = case minViewWithKey m of
  Nothing -> Tip
  Just ((k, x), r) -> maybe r (\y -> insertMin k y r) (f x)
updateMax f m = case maxViewWithKey m of
  Nothing -> Tip
  Just ((k, x), r) -> maybe r (\y -> insertMax k y r) (f x)

-- | The entry with this key or the next larger one.
lookupGE :: (Ord k) => k -> Map k a -> Maybe (k, a)
-- | The entry with the next smaller key.
lookupLT :: (Ord k) => k -> Map k a -> Maybe (k, a)
lookupLT k = go Nothing
  where
    go b Tip = b
    go b (Bin _ kx x l r) = if kx < k then go (Just (kx, x)) r else go b l

-- | The entry with the next larger key.
lookupGT :: (Ord k) => k -> Map k a -> Maybe (k, a)
lookupGT k = go Nothing
  where
    go b Tip = b
    go b (Bin _ kx x l r) = if kx > k then go (Just (kx, x)) l else go b r

-- | The entry with this key or the next smaller one.
--
-- >>> Map.lookupLE 7 (Map.fromList [(5, 'a'), (10, 'b')])
-- Just (5,'a')
lookupLE :: (Ord k) => k -> Map k a -> Maybe (k, a)
lookupLE k = go Nothing
  where
    go b Tip = b
    go b (Bin _ kx x l r) = case compare k kx of LT -> go b l; EQ -> Just (kx, x); GT -> go (Just (kx, x)) r

lookupGE k = go Nothing
  where
    go b Tip = b
    go b (Bin _ kx x l r) = case compare k kx of LT -> go (Just (kx, x)) l; EQ -> Just (kx, x); GT -> go b r

-- | The entry at a position in the order of the keys, counted from 0. It fails if there is
-- none.
elemAt :: Int -> Map k a -> (k, a)
elemAt _ Tip = error "Map.elemAt: index out of range"
elemAt i (Bin _ k x l r) = case compare i (size l) of LT -> elemAt i l; EQ -> (k, x); GT -> elemAt (i - size l - 1) r

-- | The position of a key, counted from 0, if it is in the map.
lookupIndex :: (Ord k) => k -> Map k a -> Maybe Int
lookupIndex k = go 0
  where
    go _ Tip = Nothing
    go !i (Bin _ kx _ l r) = case compare k kx of LT -> go i l; EQ -> Just (i + size l); GT -> go (i + size l + 1) r

-- | The position of a key, counted from 0. It fails if the key is not in the map.
findIndex :: (Ord k) => k -> Map k a -> Int
findIndex k m = maybe (error "Map.findIndex: element is not in the map") id (lookupIndex k m)

-- | Removes the entry at a position. It fails if there is none.
deleteAt :: Int -> Map k a -> Map k a
deleteAt i m = let (a, b) = P.splitAt i (toAscList m) in fromDistinctAscList (a ++ P.drop 1 b)

-- | All but the entries with the smallest keys, this many.
drop :: Int -> Map k a -> Map k a
-- | The entries with the smallest keys, this many.
take :: Int -> Map k a -> Map k a
take n = fromDistinctAscList . P.take n . toAscList
drop n = fromDistinctAscList . P.drop n . toAscList

-- | Both 'take' and 'drop'.
splitAt :: Int -> Map k a -> (Map k a, Map k a)
splitAt n m = (take n m, drop n m)

foldlM' :: (Monad m) => (b -> a -> m b) -> b -> [a] -> m b
foldlM' f z xs = P.foldr (\x k a -> f a x >>= k) return xs z

-- | Is the map in order inside? Only wrong use of functions such as 'mapKeysMonotonic' and
-- 'fromDistinctAscList' can make it 'False'.
valid :: (Ord k) => Map k a -> Bool
valid m = let ks = keys m in and (zipWith (<) ks (P.drop 1 ks))
