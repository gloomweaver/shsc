-- | Folding over what is never empty.
module Data.Foldable1 (Foldable1 (..), foldr1, foldr1', foldl1, foldl1', intercalate1, foldrM1, foldlM1, foldrMapM1, foldlMapM1, maximumBy, minimumBy) where

import Data.Complex (Complex (..))
import Data.Functor.Compose
import Data.Functor.Identity
import qualified Data.Functor.Product as F
import qualified Data.Functor.Sum as F
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Monoid as M
import Data.Ord (Down (..))
import Data.Semigroup (Dual (..), First (..), Last (..), Max (..), Min (..), Product (..), Semigroup (..), Sum (..))
import Data.Tree (Tree (..))
import Data.Tuple (Solo (..))
import GHC.Generics (M1 (..), Par1 (..), Rec1 (..), V1, (:*:) (..), (:+:) (..), (:.:) (..))
import Prelude hiding (foldl1, foldr1, head, last, maximum, minimum)

class (Foldable t) => Foldable1 t where
  {-# MINIMAL foldMap1 | foldrMap1 #-}
  fold1 :: (Semigroup m) => t m -> m
  fold1 = foldMap1 id
  foldMap1 :: (Semigroup m) => (a -> m) -> t a -> m
  foldMap1 f = foldrMap1 f (\a m -> f a <> m)
  foldMap1' :: (Semigroup m) => (a -> m) -> t a -> m
  foldMap1' f = foldlMap1' f (\m a -> m <> f a)
  toNonEmpty :: t a -> NonEmpty a
  toNonEmpty t = runDList (foldMap1 (\a -> DList (a :|)) t) []
  maximum, minimum :: (Ord a) => t a -> a
  maximum = getMax . foldMap1' Max
  minimum = getMin . foldMap1' Min
  head, last :: t a -> a
  head = getFirst . foldMap1 First
  last = getLast . foldMap1 Last
  foldrMap1 :: (a -> b) -> (a -> b -> b) -> t a -> b
  foldrMap1 f g xs = go (toNonEmpty xs)
    where
      go (a :| []) = f a
      go (a :| b : bs) = g a (go (b :| bs))
  foldlMap1', foldlMap1 :: (a -> b) -> (b -> a -> b) -> t a -> b
  foldlMap1' f g xs = case toNonEmpty xs of a :| as -> let z = f a in z `seq` go z as
    where
      go z [] = z
      go z (b : bs) = let y = g z b in y `seq` go y bs
  foldlMap1 f g xs = case toNonEmpty xs of a :| as -> foldl g (f a) as
  foldrMap1' :: (a -> b) -> (a -> b -> b) -> t a -> b
  foldrMap1' f g xs = case NE.reverse (toNonEmpty xs) of a :| as -> let z = f a in z `seq` go z as
    where
      go z [] = z
      go z (b : bs) = let y = g b z in y `seq` go y bs

-- | A list that is not empty once it gets its end.
newtype DList a = DList {runDList :: [a] -> NonEmpty a}

instance Semigroup (DList a) where DList f <> DList g = DList (\xs -> f (NE.toList (g xs)))

foldr1, foldr1', foldl1, foldl1' :: (Foldable1 t) => (a -> a -> a) -> t a -> a
foldr1 = foldrMap1 id
foldr1' = foldrMap1' id
foldl1 = foldlMap1 id
foldl1' = foldlMap1' id

intercalate1 :: (Foldable1 t, Semigroup m) => m -> t m -> m
intercalate1 = flip intercalateMap1 id

intercalateMap1 :: (Foldable1 t, Semigroup m) => m -> (a -> m) -> t a -> m
intercalateMap1 j f = foldrMap1 f (\a m -> f a <> j <> m)

foldrM1, foldlM1 :: (Foldable1 t, Monad m) => (a -> a -> m a) -> t a -> m a
foldrM1 = foldrMapM1 return
foldlM1 = foldlMapM1 return

foldrMapM1 :: (Foldable1 t, Monad m) => (a -> m b) -> (a -> b -> m b) -> t a -> m b
foldrMapM1 g f = go . toNonEmpty
  where
    go (e :| es) = case es of
      [] -> g e
      x : xs -> go (x :| xs) >>= f e

foldlMapM1 :: (Foldable1 t, Monad m) => (a -> m b) -> (b -> a -> m b) -> t a -> m b
foldlMapM1 g f t = case toNonEmpty t of x :| xs -> g x >>= \y -> go y xs
  where
    go y [] = return y
    go y (a : as) = f y a >>= \z -> go z as

maximumBy, minimumBy :: (Foldable1 t) => (a -> a -> Ordering) -> t a -> a
maximumBy cmp = foldl1' (\x y -> case cmp x y of GT -> x; _ -> y)
minimumBy cmp = foldl1' (\x y -> case cmp x y of GT -> y; _ -> x)

instance Foldable1 NonEmpty where
  foldMap1 f (x :| xs) = go (f x) xs
    where
      go y [] = y
      go y (z : zs) = y <> go (f z) zs
  toNonEmpty = id
  head = NE.head
  last = NE.last

instance Foldable1 Identity where foldMap1 f (Identity x) = f x

instance Foldable1 Down where foldMap1 f (Down x) = f x

instance Foldable1 Complex where foldMap1 f (x :+ y) = f x <> f y

instance Foldable1 Tree where
  foldMap1 f (Node x []) = f x
  foldMap1 f (Node x (y : ys)) = f x <> foldMap1 (foldMap1 f) (y :| ys)

instance Foldable1 Solo where foldMap1 f (MkSolo x) = f x

instance Foldable1 ((,) a) where foldMap1 f (_, y) = f y

instance Foldable1 Dual where foldMap1 f (Dual x) = f x

instance Foldable1 Sum where foldMap1 f (Sum x) = f x

instance Foldable1 Product where foldMap1 f (Product x) = f x

instance Foldable1 Min where foldMap1 f (Min x) = f x

instance Foldable1 Max where foldMap1 f (Max x) = f x

instance Foldable1 First where foldMap1 f (First x) = f x

instance Foldable1 Last where foldMap1 f (Last x) = f x

instance (Foldable1 f) => Foldable1 (M.Alt f) where foldMap1 g (M.Alt m) = foldMap1 g m

instance (Foldable1 f) => Foldable1 (M.Ap f) where foldMap1 g (M.Ap m) = foldMap1 g m

instance (Foldable1 f, Foldable1 g) => Foldable1 (F.Product f g) where foldMap1 f (F.Pair x y) = foldMap1 f x <> foldMap1 f y

instance (Foldable1 f, Foldable1 g) => Foldable1 (F.Sum f g) where
  foldMap1 f (F.InL x) = foldMap1 f x
  foldMap1 f (F.InR y) = foldMap1 f y

instance (Foldable1 f, Foldable1 g) => Foldable1 (Compose f g) where foldMap1 f (Compose x) = foldMap1 (foldMap1 f) x

instance Foldable1 V1 where foldMap1 _ x = x `seq` error "foldMap1 @V1"

instance Foldable1 Par1 where foldMap1 f (Par1 x) = f x

instance (Foldable1 f) => Foldable1 (Rec1 f) where foldMap1 f (Rec1 x) = foldMap1 f x

instance (Foldable1 f) => Foldable1 (M1 i c f) where foldMap1 f (M1 x) = foldMap1 f x

instance (Foldable1 f, Foldable1 g) => Foldable1 (f :+: g) where
  foldMap1 f (L1 x) = foldMap1 f x
  foldMap1 f (R1 y) = foldMap1 f y

instance (Foldable1 f, Foldable1 g) => Foldable1 (f :*: g) where foldMap1 f (x :*: y) = foldMap1 f x <> foldMap1 f y

instance (Foldable1 f, Foldable1 g) => Foldable1 (f :.: g) where foldMap1 f (Comp1 x) = foldMap1 (foldMap1 f) x
