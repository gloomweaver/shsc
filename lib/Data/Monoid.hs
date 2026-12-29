module Data.Monoid (Monoid (..), (<>), Dual (..), Endo (..), All (..), Any (..), Sum (..), Product (..), First (..), Last (..), Alt (..), Ap (..)) where

import Shsc.Base (Alternative (..), Endo (..), NonEmpty (..))

newtype Dual a = Dual {getDual :: a} deriving (Eq, Ord, Read, Show, Bounded)

instance (Semigroup a) => Semigroup (Dual a) where Dual a <> Dual b = Dual (b <> a)

instance (Monoid a) => Monoid (Dual a) where mempty = Dual mempty

newtype All = All {getAll :: Bool} deriving (Eq, Ord, Read, Show, Bounded)

instance Semigroup All where All a <> All b = All (a && b)

instance Monoid All where mempty = All True

newtype Any = Any {getAny :: Bool} deriving (Eq, Ord, Read, Show, Bounded)

instance Semigroup Any where Any a <> Any b = Any (a || b)

instance Monoid Any where mempty = Any False

newtype Sum a = Sum {getSum :: a} deriving (Eq, Ord, Read, Show, Bounded, Num)

instance (Num a) => Semigroup (Sum a) where Sum a <> Sum b = Sum (a + b)

instance (Num a) => Monoid (Sum a) where mempty = Sum 0

instance Functor Sum where fmap f (Sum a) = Sum (f a)

newtype Product a = Product {getProduct :: a} deriving (Eq, Ord, Read, Show, Bounded, Num)

instance (Num a) => Semigroup (Product a) where Product a <> Product b = Product (a * b)

instance (Num a) => Monoid (Product a) where mempty = Product 1

instance Functor Product where fmap f (Product a) = Product (f a)

newtype First a = First {getFirst :: Maybe a} deriving (Eq, Ord, Read, Show)

instance Semigroup (First a) where
  First Nothing <> b = b
  a <> _ = a
  sconcat (a :| as) = a <> mconcat as

instance Monoid (First a) where mempty = First Nothing

newtype Last a = Last {getLast :: Maybe a} deriving (Eq, Ord, Read, Show)

instance Semigroup (Last a) where
  a <> Last Nothing = a
  _ <> b = b

instance Monoid (Last a) where mempty = Last Nothing

newtype Alt f a = Alt {getAlt :: f a}

instance (Alternative f) => Semigroup (Alt f a) where Alt a <> Alt b = Alt (a <|> b)

instance (Alternative f) => Monoid (Alt f a) where mempty = Alt empty

newtype Ap f a = Ap {getAp :: f a}

instance (Applicative f, Semigroup a) => Semigroup (Ap f a) where Ap x <> Ap y = Ap (liftA2 (<>) x y)

instance (Applicative f, Monoid a) => Monoid (Ap f a) where mempty = Ap (pure mempty)
