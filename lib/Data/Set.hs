-- | Sets as size-balanced trees.
module Data.Set
  ( Set,
    empty,
    singleton,
    fromList,
    fromAscList,
    fromDistinctAscList,
    fromDescList,
    insert,
    delete,
    member,
    notMember,
    null,
    size,
    isSubsetOf,
    isProperSubsetOf,
    disjoint,
    union,
    unions,
    difference,
    (\\),
    intersection,
    cartesianProduct,
    powerSet,
    filter,
    partition,
    split,
    splitMember,
    map,
    mapMonotonic,
    foldr,
    foldl,
    foldr',
    foldl',
    fold,
    lookupMin,
    lookupMax,
    findMin,
    findMax,
    deleteMin,
    deleteMax,
    minView,
    maxView,
    deleteFindMin,
    deleteFindMax,
    elems,
    toList,
    toAscList,
    toDescList,
    lookupLT,
    lookupGT,
    lookupLE,
    lookupGE,
    elemAt,
    findIndex,
    lookupIndex,
    take,
    drop,
    splitAt,
    takeWhileAntitone,
    dropWhileAntitone,
    alterF,
  )
where

import qualified Data.Foldable as F
import qualified Data.List as L
import Prelude hiding (drop, filter, foldl, foldl', foldr, map, null, splitAt, take)
import qualified Prelude as P

infixl 9 \\

data Set a = Bin !Int !a !(Set a) !(Set a) | Tip

instance (Eq a) => Eq (Set a) where a == b = size a == size b && toAscList a == toAscList b

instance (Ord a) => Ord (Set a) where compare a b = compare (toAscList a) (toAscList b)

instance (Show a) => Show (Set a) where showsPrec p s = showParen (p > 10) (showString "fromList " . shows (toList s))

instance (Read a, Ord a) => Read (Set a) where
  readsPrec d = readParen (d > 10) (\r -> [(fromList xs, t) | ("fromList", s) <- lex r, (xs, t) <- readsPrec 11 s])

instance (Ord a) => Semigroup (Set a) where (<>) = union

instance (Ord a) => Monoid (Set a) where mempty = empty

instance Foldable Set where
  foldr = foldr
  foldl = foldl
  foldl' = foldl'
  foldMap f t = go t
    where
      go Tip = mempty
      go (Bin 1 k _ _) = f k
      go (Bin _ k l r) = go l <> (f k <> go r)
  length = size
  null = null
  toList = toList
  minimum = findMin
  maximum = findMax

empty :: Set a
empty = Tip

singleton :: a -> Set a
singleton x = Bin 1 x Tip Tip

null :: Set a -> Bool
null Tip = True
null _ = False

size :: Set a -> Int
size Tip = 0
size (Bin n _ _ _) = n

member, notMember :: (Ord a) => a -> Set a -> Bool
member !x = go
  where
    go Tip = False
    go (Bin _ y l r) = case compare x y of LT -> go l; GT -> go r; EQ -> True
notMember a t = not (member a t)

bin :: a -> Set a -> Set a -> Set a
bin x l r = Bin (size l + size r + 1) x l r

balance :: a -> Set a -> Set a -> Set a
balance x l r
  | sl + sr <= 1 = Bin (sl + sr + 1) x l r
  | sr > 3 * sl = rotateL x l r
  | sl > 3 * sr = rotateR x l r
  | otherwise = Bin (sl + sr + 1) x l r
  where
    sl = size l
    sr = size r

rotateL, rotateR :: a -> Set a -> Set a -> Set a
rotateL x l r@(Bin _ y ly ry)
  | size ly < 2 * size ry = bin y (bin x l ly) ry
  | Bin _ z t2 t3 <- ly = bin z (bin x l t2) (bin y t3 ry)
rotateL x l r = bin x l r
rotateR x l@(Bin _ y ly ry) r
  | size ry < 2 * size ly = bin y ly (bin x ry r)
  | Bin _ z t2 t3 <- ry = bin z (bin y ly t2) (bin x t3 r)
rotateR x l r = bin x l r

insert :: (Ord a) => a -> Set a -> Set a
insert !x = go
  where
    go Tip = singleton x
    go (Bin n y l r) = case compare x y of
      LT -> balance y (go l) r
      GT -> balance y l (go r)
      EQ -> Bin n x l r

delete :: (Ord a) => a -> Set a -> Set a
delete !x = go
  where
    go Tip = Tip
    go (Bin _ y l r) = case compare x y of
      LT -> balance y (go l) r
      GT -> balance y l (go r)
      EQ -> glue l r

glue :: Set a -> Set a -> Set a
glue Tip r = r
glue l Tip = l
glue l r
  | size l > size r = let (m, l') = deleteFindMax l in balance m l' r
  | otherwise = let (m, r') = deleteFindMin r in balance m l r'

deleteFindMin, deleteFindMax :: Set a -> (a, Set a)
deleteFindMin t = case t of
  Bin _ x Tip r -> (x, r)
  Bin _ x l r -> let (m, l') = deleteFindMin l in (m, balance x l' r)
  Tip -> (error "Set.deleteFindMin: can not return the minimal element of an empty set", Tip)
deleteFindMax t = case t of
  Bin _ x l Tip -> (x, l)
  Bin _ x l r -> let (m, r') = deleteFindMax r in (m, balance x l r')
  Tip -> (error "Set.deleteFindMax: can not return the maximal element of an empty set", Tip)

-- | Joins trees of any size around an element.
link :: a -> Set a -> Set a -> Set a
link x Tip r = insertMin x r
link x l Tip = insertMax x l
link x l@(Bin sl y ly ry) r@(Bin sr z lz rz)
  | 3 * sl < sr = balance z (link x l lz) rz
  | 3 * sr < sl = balance y ly (link x ry r)
  | otherwise = bin x l r

insertMin, insertMax :: a -> Set a -> Set a
insertMin x Tip = singleton x
insertMin x (Bin _ y l r) = balance y (insertMin x l) r
insertMax x Tip = singleton x
insertMax x (Bin _ y l r) = balance y l (insertMax x r)

merge :: Set a -> Set a -> Set a
merge Tip r = r
merge l Tip = l
merge l@(Bin sl x lx rx) r@(Bin sr y ly ry)
  | 3 * sl < sr = balance y (merge l ly) ry
  | 3 * sr < sl = balance x lx (merge rx r)
  | otherwise = glue l r

split :: (Ord a) => a -> Set a -> (Set a, Set a)
split x t = let (l, _, r) = splitMember x t in (l, r)

splitMember :: (Ord a) => a -> Set a -> (Set a, Bool, Set a)
splitMember _ Tip = (Tip, False, Tip)
splitMember x (Bin _ y l r) = case compare x y of
  LT -> let (lt, f, gt) = splitMember x l in (lt, f, link y gt r)
  GT -> let (lt, f, gt) = splitMember x r in (link y l lt, f, gt)
  EQ -> (l, True, r)

union, difference, (\\), intersection :: (Ord a) => Set a -> Set a -> Set a
union t1 Tip = t1
union Tip t2 = t2
union t1 (Bin 1 x _ _) = if member x t1 then t1 else insert x t1
union (Bin _ x l r) t2 = let (l2, r2) = split x t2 in link x (union l l2) (union r r2)
difference Tip _ = Tip
difference t1 Tip = t1
difference t1 (Bin _ x l r) = let (l1, r1) = split x t1 in merge (difference l1 l) (difference r1 r)
(\\) = difference
intersection Tip _ = Tip
intersection _ Tip = Tip
intersection (Bin _ x l r) t2 =
  let (l2, f, r2) = splitMember x t2; l' = intersection l l2; r' = intersection r r2
   in if f then link x l' r' else merge l' r'

unions :: (Foldable f, Ord a) => f (Set a) -> Set a
unions = F.foldl' union empty

isSubsetOf, isProperSubsetOf, disjoint :: (Ord a) => Set a -> Set a -> Bool
isSubsetOf a b = size a <= size b && P.all (`member` b) (toList a)
isProperSubsetOf a b = size a < size b && isSubsetOf a b
disjoint a b = null (intersection a b)

cartesianProduct :: Set a -> Set b -> Set (a, b)
cartesianProduct a b = fromDistinctAscList [(x, y) | x <- toAscList a, y <- toAscList b]

powerSet :: Set a -> Set (Set a)
powerSet xs0 = insertMin empty (foldr' step Tip xs0)
  where
    step x pxs = glue (insertMin (singleton x) (mapMonotonic (insertMin x) pxs)) pxs

filter :: (a -> Bool) -> Set a -> Set a
filter _ Tip = Tip
filter p (Bin _ x l r)
  | p x = link x (filter p l) (filter p r)
  | otherwise = merge (filter p l) (filter p r)

partition :: (a -> Bool) -> Set a -> (Set a, Set a)
partition p t = (filter p t, filter (not . p) t)

map :: (Ord b) => (a -> b) -> Set a -> Set b
map f = fromList . P.map f . toList

mapMonotonic :: (a -> b) -> Set a -> Set b
mapMonotonic _ Tip = Tip
mapMonotonic f (Bin n x l r) = Bin n (f x) (mapMonotonic f l) (mapMonotonic f r)

fold, foldr, foldr' :: (a -> b -> b) -> b -> Set a -> b
fold = foldr
foldr f z = go z
  where
    go z' Tip = z'
    go z' (Bin _ x l r) = go (f x (go z' r)) l
foldr' f z = go z
  where
    go !z' Tip = z'
    go z' (Bin _ x l r) = let !z'' = go z' r in go (f x z'') l

foldl, foldl' :: (b -> a -> b) -> b -> Set a -> b
foldl f z = go z
  where
    go z' Tip = z'
    go z' (Bin _ x l r) = go (f (go z' l) x) r
foldl' f z = go z
  where
    go !z' Tip = z'
    go z' (Bin _ x l r) = let !z'' = go z' l in go (f z'' x) r

lookupMin, lookupMax :: Set a -> Maybe a
lookupMin Tip = Nothing
lookupMin (Bin _ x Tip _) = Just x
lookupMin (Bin _ _ l _) = lookupMin l
lookupMax Tip = Nothing
lookupMax (Bin _ x _ Tip) = Just x
lookupMax (Bin _ _ _ r) = lookupMax r

findMin, findMax :: Set a -> a
findMin t = maybe (error "Set.findMin: empty set has no minimal element") id (lookupMin t)
findMax t = maybe (error "Set.findMax: empty set has no maximal element") id (lookupMax t)

deleteMin, deleteMax :: Set a -> Set a
deleteMin Tip = Tip
deleteMin t = snd (deleteFindMin t)
deleteMax Tip = Tip
deleteMax t = snd (deleteFindMax t)

minView, maxView :: Set a -> Maybe (a, Set a)
minView Tip = Nothing
minView t = Just (deleteFindMin t)
maxView Tip = Nothing
maxView t = Just (deleteFindMax t)

elems, toList, toAscList, toDescList :: Set a -> [a]
elems = toAscList
toList = toAscList
toAscList = foldr (:) []
toDescList = foldl (flip (:)) []

fromList :: (Ord a) => [a] -> Set a
fromList xs
  | increasing xs = fromDistinctAscList xs
  | otherwise = P.foldl' (flip insert) Tip xs
  where
    increasing (a : r@(b : _)) = a < b && increasing r
    increasing _ = True

fromAscList, fromDescList :: (Eq a) => [a] -> Set a
fromAscList = fromDistinctAscList . P.map P.last . L.group
fromDescList = fromDistinctAscList . P.map P.head . L.group . reverse

fromDistinctAscList :: [a] -> Set a
fromDistinctAscList xs0 = fst (build (length xs0) xs0)
  where
    build 0 xs = (Tip, xs)
    build n xs =
      let nl = n `div` 2
          (l, x, xs'') = case build nl xs of (l', y : ys) -> (l', y, ys); _ -> error "fromDistinctAscList"
          (r, xs''') = build (n - nl - 1) xs''
       in (bin x l r, xs''')

lookupLT, lookupGT, lookupLE, lookupGE :: (Ord a) => a -> Set a -> Maybe a
lookupLT x = go Nothing
  where
    go b Tip = b
    go b (Bin _ y l r) = if y < x then go (Just y) r else go b l
lookupGT x = go Nothing
  where
    go b Tip = b
    go b (Bin _ y l r) = if y > x then go (Just y) l else go b r
lookupLE x = go Nothing
  where
    go b Tip = b
    go b (Bin _ y l r) = case compare x y of LT -> go b l; EQ -> Just y; GT -> go (Just y) r
lookupGE x = go Nothing
  where
    go b Tip = b
    go b (Bin _ y l r) = case compare x y of LT -> go (Just y) l; EQ -> Just y; GT -> go b r

elemAt :: Int -> Set a -> a
elemAt _ Tip = error "Set.elemAt: index out of range"
elemAt i (Bin _ x l r) = case compare i (size l) of LT -> elemAt i l; EQ -> x; GT -> elemAt (i - size l - 1) r

lookupIndex :: (Ord a) => a -> Set a -> Maybe Int
lookupIndex x = go 0
  where
    go _ Tip = Nothing
    go !i (Bin _ y l r) = case compare x y of LT -> go i l; EQ -> Just (i + size l); GT -> go (i + size l + 1) r

findIndex :: (Ord a) => a -> Set a -> Int
findIndex x t = maybe (error "Set.findIndex: element is not in the set") id (lookupIndex x t)

take, drop :: Int -> Set a -> Set a
take n = fromDistinctAscList . P.take n . toAscList
drop n = fromDistinctAscList . P.drop n . toAscList

splitAt :: Int -> Set a -> (Set a, Set a)
splitAt n t = (take n t, drop n t)

takeWhileAntitone, dropWhileAntitone :: (a -> Bool) -> Set a -> Set a
takeWhileAntitone p = fromDistinctAscList . takeWhile p . toAscList
dropWhileAntitone p = fromDistinctAscList . dropWhile p . toAscList

alterF :: (Ord a, Functor f) => (Bool -> f Bool) -> a -> Set a -> f (Set a)
alterF f x t = fmap (\b -> if b then insert x t else delete x t) (f (member x t))
