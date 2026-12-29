module Data.Semigroup (Semigroup (..), Min (..), Max (..), First (..), Last (..), Dual (..), Endo (..), All (..), Any (..), Sum (..), Product (..), mtimesDefault) where

import Data.Monoid (All (..), Any (..), Dual (..), Endo (..), Product (..), Sum (..))
import Shsc.Base (NonEmpty (..), Semigroup (..))

newtype Min a = Min {getMin :: a} deriving (Eq, Ord, Read, Show, Bounded, Num)

instance (Ord a) => Semigroup (Min a) where Min a <> Min b = Min (min a b)

instance (Ord a, Bounded a) => Monoid (Min a) where mempty = maxBound

newtype Max a = Max {getMax :: a} deriving (Eq, Ord, Read, Show, Bounded, Num)

instance (Ord a) => Semigroup (Max a) where Max a <> Max b = Max (max a b)

instance (Ord a, Bounded a) => Monoid (Max a) where mempty = minBound

newtype First a = First {getFirst :: a} deriving (Eq, Ord, Read, Show, Bounded)

instance Semigroup (First a) where
  a <> _ = a
  sconcat (a :| _) = a

newtype Last a = Last {getLast :: a} deriving (Eq, Ord, Read, Show, Bounded)

instance Semigroup (Last a) where _ <> b = b

mtimesDefault :: (Integral b, Monoid a) => b -> a -> a
mtimesDefault n x
  | n == 0 = mempty
  | otherwise = stimes n x
