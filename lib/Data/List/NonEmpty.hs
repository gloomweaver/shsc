-- | Lists that are never empty.
module Data.List.NonEmpty (NonEmpty (..), map, intersperse, scanl, scanr, scanl1, scanr1, transpose, sortBy, sortWith, sortOn, length, head, tail, last, init, singleton, (<|), cons, uncons, unfoldr, sort, reverse, inits, inits1, tails, tails1, append, appendList, prependList, iterate, repeat, cycle, unfold, insert, some1, take, drop, splitAt, takeWhile, dropWhile, span, break, filter, partition, group, groupBy, groupWith, groupAllWith, group1, groupBy1, groupWith1, groupAllWith1, permutations, permutations1, isPrefixOf, nub, nubBy, (!!), zip, zipWith, unzip, fromList, toList, nonEmpty, xor) where

import qualified Data.Foldable as F
import qualified Data.List as L
import Shsc.Base (Alternative (..), NonEmpty (..))
import Prelude hiding (break, cycle, drop, dropWhile, filter, head, init, iterate, last, length, map, repeat, reverse, scanl, scanl1, scanr, scanr1, span, splitAt, tail, take, takeWhile, unzip, zip, zipWith, (!!))
import qualified Prelude as P

infixl 9 !!

infixr 5 <|

map :: (a -> b) -> NonEmpty a -> NonEmpty b
map f (a :| as) = f a :| P.map f as

head, last :: NonEmpty a -> a
head (a :| _) = a
last (a :| as) = P.last (a : as)

tail, init, toList :: NonEmpty a -> [a]
tail (_ :| as) = as
init (a :| as) = P.init (a : as)
toList (a :| as) = a : as

fromList :: [a] -> NonEmpty a
fromList (a : as) = a :| as
fromList [] = errorWithoutStackTrace "NonEmpty.fromList: empty list"

nonEmpty :: [a] -> Maybe (NonEmpty a)
nonEmpty [] = Nothing
nonEmpty (a : as) = Just (a :| as)

cons, (<|) :: a -> NonEmpty a -> NonEmpty a
cons a (b :| bs) = a :| b : bs
(<|) = cons

singleton :: a -> NonEmpty a
singleton a = a :| []

length :: NonEmpty a -> Int
length (_ :| xs) = 1 + P.length xs

zip :: NonEmpty a -> NonEmpty b -> NonEmpty (a, b)
zip (x :| xs) (y :| ys) = (x, y) :| P.zip xs ys

zipWith :: (a -> b -> c) -> NonEmpty a -> NonEmpty b -> NonEmpty c
zipWith f (x :| xs) (y :| ys) = f x y :| P.zipWith f xs ys

reverse :: NonEmpty a -> NonEmpty a
reverse = fromList . P.reverse . toList

sort :: (Ord a) => NonEmpty a -> NonEmpty a
sort = fromList . L.sort . toList

sortBy :: (a -> a -> Ordering) -> NonEmpty a -> NonEmpty a
sortBy f = fromList . L.sortBy f . toList

filter :: (a -> Bool) -> NonEmpty a -> [a]
filter p = P.filter p . toList

take, drop :: Int -> NonEmpty a -> [a]
take n = P.take n . toList
drop n = P.drop n . toList

group :: (Foldable f, Eq a) => f a -> [NonEmpty a]
group = groupBy (==)

groupBy :: (Foldable f) => (a -> a -> Bool) -> f a -> [NonEmpty a]
groupBy eq0 = go eq0 . F.toList
  where
    go _ [] = []
    go eq (x : xs) = (x :| ys) : go eq zs where (ys, zs) = P.span (eq x) xs

-- | Applies a list function that keeps lists nonempty.
lift :: (Foldable f) => ([a] -> [b]) -> f a -> NonEmpty b
lift f = fromList . f . F.toList

uncons :: NonEmpty a -> (a, Maybe (NonEmpty a))
uncons (a :| as) = (a, nonEmpty as)

unfoldr :: (a -> (b, Maybe a)) -> a -> NonEmpty b
unfoldr f a = case f a of
  (b, Nothing) -> b :| []
  (b, Just c) -> b <| unfoldr f c

unfold :: (a -> (b, Maybe a)) -> a -> NonEmpty b
unfold = unfoldr

intersperse :: a -> NonEmpty a -> NonEmpty a
intersperse a (b :| bs) = b :| (case bs of [] -> []; _ -> a : L.intersperse a bs)

scanl :: (Foldable f) => (b -> a -> b) -> b -> f a -> NonEmpty b
scanl f z = fromList . P.scanl f z . F.toList

scanr :: (Foldable f) => (a -> b -> b) -> b -> f a -> NonEmpty b
scanr f z = fromList . P.scanr f z . F.toList

scanl1, scanr1 :: (a -> a -> a) -> NonEmpty a -> NonEmpty a
scanl1 f (a :| as) = fromList (P.scanl f a as)
scanr1 f (a :| as) = fromList (P.scanr1 f (a : as))

transpose :: NonEmpty (NonEmpty a) -> NonEmpty (NonEmpty a)
transpose = fmap fromList . fromList . L.transpose . toList . fmap toList

sortWith, sortOn :: (Ord b) => (a -> b) -> NonEmpty a -> NonEmpty a
sortWith f = sortBy (\x y -> compare (f x) (f y))
sortOn f = fromList . L.sortOn f . toList

inits, tails :: (Foldable f) => f a -> NonEmpty [a]
inits = fromList . L.inits . F.toList
tails = fromList . L.tails . F.toList

inits1, tails1 :: NonEmpty a -> NonEmpty (NonEmpty a)
inits1 = fromList . P.map fromList . P.drop 1 . L.inits . toList
tails1 = fromList . P.map fromList . P.init . L.tails . toList

append :: NonEmpty a -> NonEmpty a -> NonEmpty a
append = (<>)

appendList :: NonEmpty a -> [a] -> NonEmpty a
appendList (x :| xs) ys = x :| xs ++ ys

prependList :: [a] -> NonEmpty a -> NonEmpty a
prependList [] ne = ne
prependList (x : xs) (y :| ys) = x :| xs ++ y : ys

iterate :: (a -> a) -> a -> NonEmpty a
iterate f a = a :| P.iterate f (f a)

repeat :: a -> NonEmpty a
repeat a = a :| P.repeat a

cycle :: NonEmpty a -> NonEmpty a
cycle (a :| as) = a :| as ++ P.cycle (a : as)

insert :: (Foldable f, Ord a) => a -> f a -> NonEmpty a
insert a = fromList . L.insert a . F.toList

some1 :: (Alternative f) => f a -> f (NonEmpty a)
some1 x = (:|) <$> x <*> many x

splitAt :: Int -> NonEmpty a -> ([a], [a])
splitAt n = P.splitAt n . toList

takeWhile, dropWhile :: (a -> Bool) -> NonEmpty a -> [a]
takeWhile p = P.takeWhile p . toList
dropWhile p = P.dropWhile p . toList

span, break, partition :: (a -> Bool) -> NonEmpty a -> ([a], [a])
span p = P.span p . toList
break p = span (not . p)
partition p = L.partition p . toList

groupWith :: (Eq b) => (a -> b) -> [a] -> [NonEmpty a]
groupWith f = groupBy (\x y -> f x == f y)

groupAllWith :: (Ord b) => (a -> b) -> [a] -> [NonEmpty a]
groupAllWith f = groupWith f . L.sortBy (\x y -> compare (f x) (f y))

group1 :: (Eq a) => NonEmpty a -> NonEmpty (NonEmpty a)
group1 = groupBy1 (==)

groupBy1 :: (a -> a -> Bool) -> NonEmpty a -> NonEmpty (NonEmpty a)
groupBy1 eq (x :| xs) = (x :| ys) :| groupBy eq zs where (ys, zs) = P.span (eq x) xs

groupWith1 :: (Eq b) => (a -> b) -> NonEmpty a -> NonEmpty (NonEmpty a)
groupWith1 f = groupBy1 (\x y -> f x == f y)

groupAllWith1 :: (Ord b) => (a -> b) -> NonEmpty a -> NonEmpty (NonEmpty a)
groupAllWith1 f = groupWith1 f . sortWith f

permutations :: [a] -> NonEmpty [a]
permutations = fromList . L.permutations

permutations1 :: NonEmpty a -> NonEmpty (NonEmpty a)
permutations1 = fmap fromList . permutations . toList

isPrefixOf :: (Eq a) => [a] -> NonEmpty a -> Bool
isPrefixOf [] _ = True
isPrefixOf (y : ys) (x :| xs) = (y == x) && L.isPrefixOf ys xs

nub :: (Eq a) => NonEmpty a -> NonEmpty a
nub = nubBy (==)

nubBy :: (a -> a -> Bool) -> NonEmpty a -> NonEmpty a
nubBy eq (a :| as) = a :| L.nubBy eq (P.filter (not . eq a) as)

(!!) :: NonEmpty a -> Int -> a
(x :| xs) !! n
  | n == 0 = x
  | n > 0 = xs P.!! (n - 1)
  | otherwise = errorWithoutStackTrace "NonEmpty.!! negative index"

unzip :: (Functor f) => f (a, b) -> (f a, f b)
unzip xs = (fst <$> xs, snd <$> xs)

xor :: NonEmpty Bool -> Bool
xor (x :| xs) = foldr (/=) x xs
