module Data.List.NonEmpty (NonEmpty (..), map, head, tail, last, init, toList, fromList, nonEmpty, cons, (<|), length, zip, zipWith, reverse, sort, sortBy, group, groupBy, singleton, filter, take, drop) where

import qualified Data.Foldable as F
import qualified Data.List as L
import Shsc.Base (NonEmpty (..))
import Prelude hiding (drop, filter, head, init, last, length, map, reverse, tail, take, zip, zipWith)
import qualified Prelude as P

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
    go eq (x : xs) = (x :| ys) : groupBy eq zs where (ys, zs) = span (eq x) xs
