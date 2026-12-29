-- | Maps as size-balanced trees. The lazy and strict modules share this type.
module Shsc.Map where
import Prelude hiding (null, filter, map, foldr, foldl, foldl', lookup, take, drop, splitAt)
import qualified Prelude as P
import qualified Data.Foldable as F
import qualified Data.List as L
import qualified Data.Set as S
import Data.Functor.Identity

infixl 9 !, !?, \\
data Map k a = Bin !Int !k a !(Map k a) !(Map k a) | Tip

instance (Eq k, Eq a) => Eq (Map k a) where a == b = size a == size b && toAscList a == toAscList b
instance (Ord k, Ord a) => Ord (Map k a) where compare a b = compare (toAscList a) (toAscList b)
instance (Show k, Show a) => Show (Map k a) where showsPrec p m = showParen (p > 10) (showString "fromList " . shows (toAscList m))
instance (Ord k, Read k, Read a) => Read (Map k a) where
  readsPrec d = readParen (d > 10) (\r -> [(fromList xs, t) | ("fromList", s) <- lex r, (xs, t) <- readsPrec 11 s])
instance Ord k => Semigroup (Map k a) where (<>) = union
instance Ord k => Monoid (Map k a) where mempty = Tip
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

empty :: Map k a
empty = Tip
singleton :: k -> a -> Map k a
singleton k x = Bin 1 k x Tip Tip
null :: Map k a -> Bool
null Tip = True
null _ = False
size :: Map k a -> Int
size Tip = 0
size (Bin n _ _ _ _) = n
lookup :: Ord k => k -> Map k a -> Maybe a
lookup !k = go
  where go Tip = Nothing
        go (Bin _ kx x l r) = case compare k kx of { LT -> go l; GT -> go r; EQ -> Just x }
member, notMember :: Ord k => k -> Map k a -> Bool
member !k = go
  where go Tip = False
        go (Bin _ kx _ l r) = case compare k kx of { LT -> go l; GT -> go r; EQ -> True }
notMember k m = not (member k m)
findWithDefault :: Ord k => a -> k -> Map k a -> a
findWithDefault d k m = case lookup k m of { Nothing -> d; Just x -> x }
(!) :: Ord k => Map k a -> k -> a
m ! k = case lookup k m of { Just x -> x; Nothing -> error "Map.!: given key is not an element in the map" }
(!?) :: Ord k => Map k a -> k -> Maybe a
m !? k = lookup k m

bin :: k -> a -> Map k a -> Map k a -> Map k a
bin k x l r = Bin (size l + size r + 1) k x l r
balance :: k -> a -> Map k a -> Map k a -> Map k a
balance k x l r
  | sl + sr <= 1 = Bin (sl + sr + 1) k x l r
  | sr > 3 * sl = rotateL k x l r
  | sl > 3 * sr = rotateR k x l r
  | otherwise = Bin (sl + sr + 1) k x l r
  where sl = size l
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

insert :: Ord k => k -> a -> Map k a -> Map k a
insert !k x = go
  where go Tip = singleton k x
        go (Bin n ky y l r) = case compare k ky of
          LT -> balance ky y (go l) r
          GT -> balance ky y l (go r)
          EQ -> Bin n k x l r
insertWith :: Ord k => (a -> a -> a) -> k -> a -> Map k a -> Map k a
insertWith f = insertWithKey (\_ x y -> f x y)
insertWithKey :: Ord k => (k -> a -> a -> a) -> k -> a -> Map k a -> Map k a
insertWithKey f !k x = go
  where go Tip = singleton k x
        go (Bin n ky y l r) = case compare k ky of
          LT -> balance ky y (go l) r
          GT -> balance ky y l (go r)
          EQ -> Bin n k (f k x y) l r
insertLookupWithKey :: Ord k => (k -> a -> a -> a) -> k -> a -> Map k a -> (Maybe a, Map k a)
insertLookupWithKey f k x m = (lookup k m, insertWithKey f k x m)
delete :: Ord k => k -> Map k a -> Map k a
delete !k = go
  where go Tip = Tip
        go (Bin _ kx x l r) = case compare k kx of
          LT -> balance kx x (go l) r
          GT -> balance kx x l (go r)
          EQ -> glue l r
adjust :: Ord k => (a -> a) -> k -> Map k a -> Map k a
adjust f = adjustWithKey (\_ x -> f x)
adjustWithKey :: Ord k => (k -> a -> a) -> k -> Map k a -> Map k a
adjustWithKey f !k = go
  where go Tip = Tip
        go (Bin n kx x l r) = case compare k kx of
          LT -> Bin n kx x (go l) r
          GT -> Bin n kx x l (go r)
          EQ -> Bin n kx (f kx x) l r
update :: Ord k => (a -> Maybe a) -> k -> Map k a -> Map k a
update f = alter (>>= f)
updateWithKey :: Ord k => (k -> a -> Maybe a) -> k -> Map k a -> Map k a
updateWithKey f k = alter (>>= f k) k
updateLookupWithKey :: Ord k => (k -> a -> Maybe a) -> k -> Map k a -> (Maybe a, Map k a)
updateLookupWithKey f k m = case lookup k m of
  Nothing -> (Nothing, m)
  Just x -> case f k x of { Nothing -> (Just x, delete k m); Just y -> (Just y, insert k y m) }
alter :: Ord k => (Maybe a -> Maybe a) -> k -> Map k a -> Map k a
alter f !k = go
  where go Tip = case f Nothing of { Nothing -> Tip; Just x -> singleton k x }
        go (Bin n kx x l r) = case compare k kx of
          LT -> balance kx x (go l) r
          GT -> balance kx x l (go r)
          EQ -> case f (Just x) of { Just x' -> Bin n kx x' l r; Nothing -> glue l r }
alterF :: (Ord k, Functor f) => (Maybe a -> f (Maybe a)) -> k -> Map k a -> f (Map k a)
alterF f k m = fmap (maybe (delete k m) (\x -> insert k x m)) (f (lookup k m))

glue :: Map k a -> Map k a -> Map k a
glue Tip r = r
glue l Tip = l
glue l r | size l > size r = let ((km, m), l') = deleteFindMax l in balance km m l' r
         | otherwise = let ((km, m), r') = deleteFindMin r in balance km m l r'
deleteFindMin, deleteFindMax :: Map k a -> ((k, a), Map k a)
deleteFindMin t = case t of
  Bin _ k x Tip r -> ((k, x), r)
  Bin _ k x l r -> let (km, l') = deleteFindMin l in (km, balance k x l' r)
  Tip -> (error "Map.deleteFindMin: can not return the minimal element of an empty map", Tip)
deleteFindMax t = case t of
  Bin _ k x l Tip -> ((k, x), l)
  Bin _ k x l r -> let (km, r') = deleteFindMax r in (km, balance k x l r')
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

split :: Ord k => k -> Map k a -> (Map k a, Map k a)
split k m = let (l, _, r) = splitLookup k m in (l, r)
splitLookup :: Ord k => k -> Map k a -> (Map k a, Maybe a, Map k a)
splitLookup _ Tip = (Tip, Nothing, Tip)
splitLookup k (Bin _ kx x l r) = case compare k kx of
  LT -> let (lt, z, gt) = splitLookup k l in (lt, z, link kx x gt r)
  GT -> let (lt, z, gt) = splitLookup k r in (link kx x l lt, z, gt)
  EQ -> (l, Just x, r)

union :: Ord k => Map k a -> Map k a -> Map k a
union = unionWith const
unionWith :: Ord k => (a -> a -> a) -> Map k a -> Map k a -> Map k a
unionWith f = unionWithKey (\_ x y -> f x y)
unionWithKey :: Ord k => (k -> a -> a -> a) -> Map k a -> Map k a -> Map k a
unionWithKey _ t1 Tip = t1
unionWithKey _ Tip t2 = t2
unionWithKey f (Bin _ k x l r) t2 = let (l2, mb, r2) = splitLookup k t2
                                    in link k (case mb of { Nothing -> x; Just y -> f k x y }) (unionWithKey f l l2) (unionWithKey f r r2)
unions :: (Foldable f, Ord k) => f (Map k a) -> Map k a
unions = F.foldl' union empty
unionsWith :: (Foldable f, Ord k) => (a -> a -> a) -> f (Map k a) -> Map k a
unionsWith f = F.foldl' (unionWith f) empty
difference, (\\) :: Ord k => Map k a -> Map k b -> Map k a
difference Tip _ = Tip
difference t1 Tip = t1
difference t1 (Bin _ k _ l r) = let (l1, r1) = split k t1 in link2 (difference l1 l) (difference r1 r)
(\\) = difference
differenceWith :: Ord k => (a -> b -> Maybe a) -> Map k a -> Map k b -> Map k a
differenceWith f = mergeWithKey (\_ x y -> f x y) id (const Tip)
intersection :: Ord k => Map k a -> Map k b -> Map k a
intersection = intersectionWith const
intersectionWith :: Ord k => (a -> b -> c) -> Map k a -> Map k b -> Map k c
intersectionWith f = intersectionWithKey (\_ x y -> f x y)
intersectionWithKey :: Ord k => (k -> a -> b -> c) -> Map k a -> Map k b -> Map k c
intersectionWithKey _ Tip _ = Tip
intersectionWithKey _ _ Tip = Tip
intersectionWithKey f (Bin _ k x l r) t2 = let { (l2, mb, r2) = splitLookup k t2; l' = intersectionWithKey f l l2; r' = intersectionWithKey f r r2 }
                                           in linkMaybe k (fmap (f k x) mb) l' r'
mergeWithKey :: Ord k => (k -> a -> b -> Maybe c) -> (Map k a -> Map k c) -> (Map k b -> Map k c) -> Map k a -> Map k b -> Map k c
mergeWithKey f g1 g2 = go
  where go Tip t2 = g2 t2
        go t1 Tip = g1 t1
        go (Bin _ kx x l1 r1) t2 = let { (l2, found, r2) = splitLookup kx t2; l' = go l1 l2; r' = go r1 r2 } in case found of
          Nothing -> case g1 (singleton kx x) of { Tip -> link2 l' r'; Bin _ _ x' Tip Tip -> link kx x' l' r'; _ -> error "mergeWithKey: Given function only1 does not fulfill required conditions (see documentation)" }
          Just x2 -> linkMaybe kx (f kx x x2) l' r'
disjoint :: Ord k => Map k a -> Map k b -> Bool
disjoint a b = null (intersection a b)
isSubmapOf :: (Ord k, Eq a) => Map k a -> Map k a -> Bool
isSubmapOf = isSubmapOfBy (==)
isSubmapOfBy :: Ord k => (a -> b -> Bool) -> Map k a -> Map k b -> Bool
isSubmapOfBy f a b = size a <= size b && all (\(k, x) -> maybe False (f x) (lookup k b)) (toAscList a)
isProperSubmapOf :: (Ord k, Eq a) => Map k a -> Map k a -> Bool
isProperSubmapOf a b = size a < size b && isSubmapOf a b

map :: (a -> b) -> Map k a -> Map k b
map f = go
  where go Tip = Tip
        go (Bin n k x l r) = Bin n k (f x) (go l) (go r)
mapWithKey :: (k -> a -> b) -> Map k a -> Map k b
mapWithKey _ Tip = Tip
mapWithKey f (Bin n k x l r) = Bin n k (f k x) (mapWithKey f l) (mapWithKey f r)
traverseWithKey :: Applicative t => (k -> a -> t b) -> Map k a -> t (Map k b)
traverseWithKey f = go
  where go Tip = pure Tip
        go (Bin n k v l r) = (\l' v' r' -> Bin n k v' l' r') <$> go l <*> f k v <*> go r
mapAccum :: (a -> b -> (a, c)) -> a -> Map k b -> (a, Map k c)
mapAccum f = mapAccumWithKey (\a _ x -> f a x)
mapAccumWithKey :: (a -> k -> b -> (a, c)) -> a -> Map k b -> (a, Map k c)
mapAccumWithKey _ a Tip = (a, Tip)
mapAccumWithKey f a (Bin n k x l r) = let { (a1, l') = mapAccumWithKey f a l; (a2, x') = f a1 k x; (a3, r') = mapAccumWithKey f a2 r } in (a3, Bin n k x' l' r')
mapKeys :: Ord k2 => (k1 -> k2) -> Map k1 a -> Map k2 a
mapKeys f = fromList . foldrWithKey (\k x xs -> (f k, x) : xs) []
mapKeysWith :: Ord k2 => (a -> a -> a) -> (k1 -> k2) -> Map k1 a -> Map k2 a
mapKeysWith c f = fromListWith c . foldrWithKey (\k x xs -> (f k, x) : xs) []
mapKeysMonotonic :: (k1 -> k2) -> Map k1 a -> Map k2 a
mapKeysMonotonic _ Tip = Tip
mapKeysMonotonic f (Bin n k x l r) = Bin n (f k) x (mapKeysMonotonic f l) (mapKeysMonotonic f r)

foldr, foldr' :: (a -> b -> b) -> b -> Map k a -> b
foldr f = foldrWithKey (\_ x z -> f x z)
foldr' f = foldrWithKey' (\_ x z -> f x z)
foldl, foldl' :: (b -> a -> b) -> b -> Map k a -> b
foldl f = foldlWithKey (\z _ x -> f z x)
foldl' f = foldlWithKey' (\z _ x -> f z x)
foldrWithKey, foldrWithKey' :: (k -> a -> b -> b) -> b -> Map k a -> b
foldrWithKey f z = go z
  where go z' Tip = z'
        go z' (Bin _ k x l r) = go (f k x (go z' r)) l
foldrWithKey' f z = go z
  where go !z' Tip = z'
        go z' (Bin _ k x l r) = let !z'' = go z' r in go (f k x z'') l
foldlWithKey, foldlWithKey' :: (b -> k -> a -> b) -> b -> Map k a -> b
foldlWithKey f z = go z
  where go z' Tip = z'
        go z' (Bin _ k x l r) = go (f (go z' l) k x) r
foldlWithKey' f z = go z
  where go !z' Tip = z'
        go z' (Bin _ k x l r) = let !z'' = go z' l in go (f z'' k x) r
foldMapWithKey :: Monoid m => (k -> a -> m) -> Map k a -> m
foldMapWithKey f = go
  where go Tip = mempty
        go (Bin 1 k v _ _) = f k v
        go (Bin _ k v l r) = go l <> (f k v <> go r)

elems :: Map k a -> [a]
elems = foldr (:) []
keys :: Map k a -> [k]
keys = foldrWithKey (\k _ ks -> k : ks) []
assocs, toList, toAscList, toDescList :: Map k a -> [(k, a)]
assocs = toAscList
toList = toAscList
toAscList = foldrWithKey (\k x xs -> (k, x) : xs) []
toDescList = foldlWithKey (\xs k x -> (k, x) : xs) []
keysSet :: Map k a -> S.Set k
keysSet = S.fromDistinctAscList . keys
fromSet :: (k -> a) -> S.Set k -> Map k a
fromSet f s = fromDistinctAscList [(k, f k) | k <- S.toAscList s]
restrictKeys, withoutKeys :: Ord k => Map k a -> S.Set k -> Map k a
restrictKeys m s = filterWithKey (\k _ -> S.member k s) m
withoutKeys m s = filterWithKey (\k _ -> S.notMember k s) m
fromList :: Ord k => [(k, a)] -> Map k a
fromList xs | increasing xs = fromDistinctAscList xs
            | otherwise = P.foldl' (\m (k, x) -> insert k x m) Tip xs
  where increasing ((a, _) : r@((b, _) : _)) = a < b && increasing r
        increasing _ = True
fromListWith :: Ord k => (a -> a -> a) -> [(k, a)] -> Map k a
fromListWith f = fromListWithKey (\_ x y -> f x y)
fromListWithKey :: Ord k => (k -> a -> a -> a) -> [(k, a)] -> Map k a
fromListWithKey f = P.foldl' (\t (k, x) -> insertWithKey f k x t) Tip
fromAscList, fromDescList :: Eq k => [(k, a)] -> Map k a
fromAscList = fromAscListWithKey (\_ x _ -> x)
fromDescList = fromDistinctAscList . P.reverse . combineEq (\_ x _ -> x)
fromAscListWith :: Eq k => (a -> a -> a) -> [(k, a)] -> Map k a
fromAscListWith f = fromAscListWithKey (\_ x y -> f x y)
fromAscListWithKey :: Eq k => (k -> a -> a -> a) -> [(k, a)] -> Map k a
fromAscListWithKey f = fromDistinctAscList . combineEq f
combineEq :: Eq k => (k -> a -> a -> a) -> [(k, a)] -> [(k, a)]
combineEq f ((k1, x) : (k2, y) : r) | k1 == k2 = combineEq f ((k1, f k1 y x) : r)
combineEq f (p : r) = p : combineEq f r
combineEq _ [] = []
fromDistinctAscList, fromDistinctDescList :: [(k, a)] -> Map k a
fromDistinctDescList = fromDistinctAscList . P.reverse
fromDistinctAscList xs0 = fst (build (length xs0) xs0)
  where build 0 xs = (Tip, xs)
        build n xs = let nl = n `div` 2 in case build nl xs of
          (l, (k, x) : xs') -> case build (n - nl - 1) xs' of (r, xs'') -> (bin k x l r, xs'')
          _ -> error "fromDistinctAscList"

filter :: (a -> Bool) -> Map k a -> Map k a
filter p = filterWithKey (\_ x -> p x)
filterWithKey :: (k -> a -> Bool) -> Map k a -> Map k a
filterWithKey _ Tip = Tip
filterWithKey p (Bin _ k x l r) | p k x = link k x (filterWithKey p l) (filterWithKey p r)
                                | otherwise = link2 (filterWithKey p l) (filterWithKey p r)
partition :: (a -> Bool) -> Map k a -> (Map k a, Map k a)
partition p = partitionWithKey (\_ x -> p x)
partitionWithKey :: (k -> a -> Bool) -> Map k a -> (Map k a, Map k a)
partitionWithKey p m = (filterWithKey p m, filterWithKey (\k x -> not (p k x)) m)
mapMaybe :: (a -> Maybe b) -> Map k a -> Map k b
mapMaybe f = mapMaybeWithKey (\_ x -> f x)
mapMaybeWithKey :: (k -> a -> Maybe b) -> Map k a -> Map k b
mapMaybeWithKey _ Tip = Tip
mapMaybeWithKey f (Bin _ k x l r) = linkMaybe k (f k x) (mapMaybeWithKey f l) (mapMaybeWithKey f r)
mapEither :: (a -> Either b c) -> Map k a -> (Map k b, Map k c)
mapEither f = mapEitherWithKey (\_ x -> f x)
mapEitherWithKey :: (k -> a -> Either b c) -> Map k a -> (Map k b, Map k c)
mapEitherWithKey f m = (mapMaybeWithKey (\k x -> either Just (const Nothing) (f k x)) m, mapMaybeWithKey (\k x -> either (const Nothing) Just (f k x)) m)
takeWhileAntitone, dropWhileAntitone :: (k -> Bool) -> Map k a -> Map k a
takeWhileAntitone p = fromDistinctAscList . takeWhile (p . fst) . toAscList
dropWhileAntitone p = fromDistinctAscList . dropWhile (p . fst) . toAscList
spanAntitone :: (k -> Bool) -> Map k a -> (Map k a, Map k a)
spanAntitone p m = (takeWhileAntitone p m, dropWhileAntitone p m)

lookupMin, lookupMax :: Map k a -> Maybe (k, a)
lookupMin Tip = Nothing
lookupMin (Bin _ k x Tip _) = Just (k, x)
lookupMin (Bin _ _ _ l _) = lookupMin l
lookupMax Tip = Nothing
lookupMax (Bin _ k x _ Tip) = Just (k, x)
lookupMax (Bin _ _ _ _ r) = lookupMax r
findMin, findMax :: Map k a -> (k, a)
findMin t = maybe (error "Map.findMin: empty map has no minimal element") id (lookupMin t)
findMax t = maybe (error "Map.findMax: empty map has no maximal element") id (lookupMax t)
deleteMin, deleteMax :: Map k a -> Map k a
deleteMin Tip = Tip
deleteMin t = snd (deleteFindMin t)
deleteMax Tip = Tip
deleteMax t = snd (deleteFindMax t)
minView, maxView :: Map k a -> Maybe (a, Map k a)
minView = fmap (\((_, x), m) -> (x, m)) . minViewWithKey
maxView = fmap (\((_, x), m) -> (x, m)) . maxViewWithKey
minViewWithKey, maxViewWithKey :: Map k a -> Maybe ((k, a), Map k a)
minViewWithKey Tip = Nothing
minViewWithKey t = Just (deleteFindMin t)
maxViewWithKey Tip = Nothing
maxViewWithKey t = Just (deleteFindMax t)
updateMin, updateMax :: (a -> Maybe a) -> Map k a -> Map k a
updateMin f m = case minViewWithKey m of
  Nothing -> Tip
  Just ((k, x), r) -> maybe r (\y -> insertMin k y r) (f x)
updateMax f m = case maxViewWithKey m of
  Nothing -> Tip
  Just ((k, x), r) -> maybe r (\y -> insertMax k y r) (f x)
lookupLT, lookupGT, lookupLE, lookupGE :: Ord k => k -> Map k a -> Maybe (k, a)
lookupLT k = go Nothing
  where go b Tip = b
        go b (Bin _ kx x l r) = if kx < k then go (Just (kx, x)) r else go b l
lookupGT k = go Nothing
  where go b Tip = b
        go b (Bin _ kx x l r) = if kx > k then go (Just (kx, x)) l else go b r
lookupLE k = go Nothing
  where go b Tip = b
        go b (Bin _ kx x l r) = case compare k kx of { LT -> go b l; EQ -> Just (kx, x); GT -> go (Just (kx, x)) r }
lookupGE k = go Nothing
  where go b Tip = b
        go b (Bin _ kx x l r) = case compare k kx of { LT -> go (Just (kx, x)) l; EQ -> Just (kx, x); GT -> go b r }
elemAt :: Int -> Map k a -> (k, a)
elemAt _ Tip = error "Map.elemAt: index out of range"
elemAt i (Bin _ k x l r) = case compare i (size l) of { LT -> elemAt i l; EQ -> (k, x); GT -> elemAt (i - size l - 1) r }
lookupIndex :: Ord k => k -> Map k a -> Maybe Int
lookupIndex k = go 0
  where go _ Tip = Nothing
        go !i (Bin _ kx _ l r) = case compare k kx of { LT -> go i l; EQ -> Just (i + size l); GT -> go (i + size l + 1) r }
findIndex :: Ord k => k -> Map k a -> Int
findIndex k m = maybe (error "Map.findIndex: element is not in the map") id (lookupIndex k m)
deleteAt :: Int -> Map k a -> Map k a
deleteAt i m = let (a, b) = P.splitAt i (toAscList m) in fromDistinctAscList (a ++ P.drop 1 b)
take, drop :: Int -> Map k a -> Map k a
take n = fromDistinctAscList . P.take n . toAscList
drop n = fromDistinctAscList . P.drop n . toAscList
splitAt :: Int -> Map k a -> (Map k a, Map k a)
splitAt n m = (take n m, drop n m)
foldlM' :: Monad m => (b -> a -> m b) -> b -> [a] -> m b
foldlM' f z xs = P.foldr (\x k a -> f a x >>= k) return xs z
valid :: Ord k => Map k a -> Bool
valid m = let ks = keys m in and (zipWith (<) ks (P.drop 1 ks))
