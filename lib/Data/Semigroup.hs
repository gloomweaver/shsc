{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE StandaloneDeriving #-}

-- | Types that can be joined, and ways to do it.
module Data.Semigroup (Semigroup (..), Min (..), Max (..), First (..), Last (..), WrappedMonoid (..), Dual (..), Endo (..), All (..), Any (..), Sum (..), Product (..), Arg (..), ArgMin, ArgMax, diff, cycle1, mtimesDefault, stimesMonoid, stimesIdempotent, stimesIdempotentMonoid) where

import Control.Monad.Fix
import Data.Bifoldable
import Data.Bifunctor
import Data.Bitraversable
import Data.Monoid (All (..), Any (..), Dual (..), Endo (..), Product (..), Sum (..))
import Shsc.Base (NonEmpty (..), Semigroup (..))

-- | Keeps the smallest.
newtype Min a = Min {getMin :: a} deriving (Eq, Ord, Read, Show, Bounded, Num, Functor, Foldable, Traversable)

instance (Ord a) => Semigroup (Min a) where Min a <> Min b = Min (min a b); stimes = stimesIdempotent

instance (Ord a, Bounded a) => Monoid (Min a) where mempty = maxBound

-- | Keeps the largest.
--
-- >>> sconcat (fmap Max (3 :| [7, 5]))
-- Max {getMax = 7}
newtype Max a = Max {getMax :: a} deriving (Eq, Ord, Read, Show, Bounded, Num, Functor, Foldable, Traversable)

instance (Ord a) => Semigroup (Max a) where Max a <> Max b = Max (max a b); stimes = stimesIdempotent

instance (Ord a, Bounded a) => Monoid (Max a) where mempty = minBound

-- | Keeps the first.
newtype First a = First {getFirst :: a} deriving (Eq, Ord, Read, Show, Bounded, Functor, Foldable, Traversable)

instance Semigroup (First a) where
  a <> _ = a
  stimes = stimesIdempotent
  sconcat (a :| _) = a

-- | Keeps the last.
newtype Last a = Last {getLast :: a} deriving (Eq, Ord, Read, Show, Bounded, Functor, Foldable, Traversable)

instance Semigroup (Last a) where _ <> b = b; stimes = stimesIdempotent

instance (Enum a) => Enum (Min a) where
  succ (Min a) = Min (succ a)
  pred (Min a) = Min (pred a)
  toEnum = Min . toEnum
  fromEnum = fromEnum . getMin
  enumFrom (Min a) = Min <$> enumFrom a
  enumFromThen (Min a) (Min b) = Min <$> enumFromThen a b
  enumFromTo (Min a) (Min b) = Min <$> enumFromTo a b
  enumFromThenTo (Min a) (Min b) (Min c) = Min <$> enumFromThenTo a b c

instance (Enum a) => Enum (Max a) where
  succ (Max a) = Max (succ a)
  pred (Max a) = Max (pred a)
  toEnum = Max . toEnum
  fromEnum = fromEnum . getMax
  enumFrom (Max a) = Max <$> enumFrom a
  enumFromThen (Max a) (Max b) = Max <$> enumFromThen a b
  enumFromTo (Max a) (Max b) = Max <$> enumFromTo a b
  enumFromThenTo (Max a) (Max b) (Max c) = Max <$> enumFromThenTo a b c

instance (Enum a) => Enum (First a) where
  succ (First a) = First (succ a)
  pred (First a) = First (pred a)
  toEnum = First . toEnum
  fromEnum = fromEnum . getFirst
  enumFrom (First a) = First <$> enumFrom a
  enumFromThen (First a) (First b) = First <$> enumFromThen a b
  enumFromTo (First a) (First b) = First <$> enumFromTo a b
  enumFromThenTo (First a) (First b) (First c) = First <$> enumFromThenTo a b c

instance (Enum a) => Enum (Last a) where
  succ (Last a) = Last (succ a)
  pred (Last a) = Last (pred a)
  toEnum = Last . toEnum
  fromEnum = fromEnum . getLast
  enumFrom (Last a) = Last <$> enumFrom a
  enumFromThen (Last a) (Last b) = Last <$> enumFromThen a b
  enumFromTo (Last a) (Last b) = Last <$> enumFromTo a b
  enumFromThenTo (Last a) (Last b) (Last c) = Last <$> enumFromThenTo a b c

instance Applicative Min where pure = Min; Min f <*> Min a = Min (f a)

instance Applicative Max where pure = Max; Max f <*> Max a = Max (f a)

instance Applicative First where pure = First; First f <*> First a = First (f a)

instance Applicative Last where pure = Last; Last f <*> Last a = Last (f a)

instance Monad Min where Min a >>= k = k a

instance Monad Max where Max a >>= k = k a

instance Monad First where First a >>= k = k a

instance Monad Last where Last a >>= k = k a

instance MonadFix Min where mfix f = fix (f . getMin)

instance MonadFix Max where mfix f = fix (f . getMax)

instance MonadFix First where mfix f = fix (f . getFirst)

instance MonadFix Last where mfix f = fix (f . getLast)

-- | A `Monoid` as a `Semigroup`.
newtype WrappedMonoid m = WrapMonoid {unwrapMonoid :: m} deriving (Eq, Ord, Read, Show, Bounded)

deriving newtype instance (Enum m) => Enum (WrappedMonoid m)

instance (Monoid m) => Semigroup (WrappedMonoid m) where WrapMonoid a <> WrapMonoid b = WrapMonoid (a `mappend` b)

instance (Monoid m) => Monoid (WrappedMonoid m) where mempty = WrapMonoid mempty

-- | A value that is compared, with another one that only comes along.
data Arg a b = Arg a b deriving (Show, Read, Functor, Foldable, Traversable)

type ArgMin a b = Min (Arg a b)

type ArgMax a b = Max (Arg a b)

instance (Eq a) => Eq (Arg a b) where Arg a _ == Arg b _ = a == b

instance (Ord a) => Ord (Arg a b) where
  Arg a _ `compare` Arg b _ = compare a b
  min x@(Arg a _) y@(Arg b _) = if a <= b then x else y
  max x@(Arg a _) y@(Arg b _) = if a >= b then x else y

instance Bifunctor Arg where bimap f g (Arg a b) = Arg (f a) (g b)

instance Bifoldable Arg where bifoldMap f g (Arg a b) = f a <> g b

instance Bitraversable Arg where bitraverse f g (Arg a b) = Arg <$> f a <*> g b

diff :: (Semigroup m) => m -> Endo m
diff = Endo . (<>)

cycle1 :: (Semigroup m) => m -> m
cycle1 xs = xs' where xs' = xs <> xs'

-- | Joins a value with itself this many times; 0 gives 'mempty'.
mtimesDefault :: (Integral b, Monoid a) => b -> a -> a
mtimesDefault n x
  | n == 0 = mempty
  | otherwise = stimes n x

stimesIdempotent :: (Integral b) => b -> a -> a
stimesIdempotent n x
  | n <= 0 = errorWithoutStackTrace "stimesIdempotent: positive multiplier expected"
  | otherwise = x

stimesIdempotentMonoid :: (Integral b, Monoid a) => b -> a -> a
stimesIdempotentMonoid n x = case compare n 0 of
  LT -> errorWithoutStackTrace "stimesIdempotentMonoid: negative multiplier"
  EQ -> mempty
  GT -> x

stimesMonoid :: (Integral b, Monoid a) => b -> a -> a
stimesMonoid n x0 = case compare n 0 of
  LT -> errorWithoutStackTrace "stimesMonoid: expected non-negative multiplier"
  EQ -> mempty
  GT -> f x0 n
  where
    f x y
      | even y = f (x `mappend` x) (y `quot` 2)
      | y == 1 = x
      | otherwise = g (x `mappend` x) (y `quot` 2) x
    g x y z
      | even y = g (x `mappend` x) (y `quot` 2) z
      | y == 1 = x `mappend` z
      | otherwise = g (x `mappend` x) (y `quot` 2) (x `mappend` z)
