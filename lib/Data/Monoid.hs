{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE StandaloneDeriving #-}

-- | Ways to join values, each as a type of its own.
module Data.Monoid (Monoid (..), Semigroup, (<>), Dual (..), Endo (..), All (..), Any (..), Sum (..), Product (..), First (..), Last (..), Alt (..), Ap (..)) where

import Shsc.Base (Alternative (..), Endo (..), MonadPlus (..), NonEmpty (..), ap, liftA2)

-- | Joins in the opposite order.
newtype Dual a = Dual {getDual :: a} deriving (Eq, Ord, Read, Show, Bounded, Functor, Foldable, Traversable)

instance (Semigroup a) => Semigroup (Dual a) where Dual a <> Dual b = Dual (b <> a)

instance (Monoid a) => Monoid (Dual a) where mempty = Dual mempty

instance Applicative Dual where pure = Dual; Dual f <*> Dual a = Dual (f a)

instance Monad Dual where Dual a >>= k = k a

-- | Joined by '(&&)'.
newtype All = All {getAll :: Bool} deriving (Eq, Ord, Read, Show, Bounded)

instance Semigroup All where All a <> All b = All (a && b)

instance Monoid All where mempty = All True

-- | Joined by '(||)'.
newtype Any = Any {getAny :: Bool} deriving (Eq, Ord, Read, Show, Bounded)

instance Semigroup Any where Any a <> Any b = Any (a || b)

instance Monoid Any where mempty = Any False

-- | Numbers joined by addition.
--
-- >>> getSum (foldMap Sum [1 .. 10])
-- 55
newtype Sum a = Sum {getSum :: a} deriving (Eq, Ord, Read, Show, Bounded, Num, Functor, Foldable, Traversable)

instance (Num a) => Semigroup (Sum a) where Sum a <> Sum b = Sum (a + b)

instance (Num a) => Monoid (Sum a) where mempty = Sum 0

instance Applicative Sum where pure = Sum; Sum f <*> Sum a = Sum (f a)

instance Monad Sum where Sum a >>= k = k a

-- | Numbers joined by multiplication.
newtype Product a = Product {getProduct :: a} deriving (Eq, Ord, Read, Show, Bounded, Num, Functor, Foldable, Traversable)

instance (Num a) => Semigroup (Product a) where Product a <> Product b = Product (a * b)

instance (Num a) => Monoid (Product a) where mempty = Product 1

instance Applicative Product where pure = Product; Product f <*> Product a = Product (f a)

instance Monad Product where Product a >>= k = k a

-- | Keeps the first value that is there. "Data.Semigroup" has another one without 'Maybe'.
newtype First a = First {getFirst :: Maybe a} deriving (Eq, Ord, Read, Show, Functor, Foldable, Traversable)

instance Semigroup (First a) where
  First Nothing <> b = b
  a <> _ = a
  sconcat (a :| as) = a <> mconcat as

instance Monoid (First a) where mempty = First Nothing

instance Applicative First where pure = First . Just; (<*>) = ap

instance Monad First where First m >>= k = First (m >>= getFirst . k)

-- | Keeps the last value that is there. "Data.Semigroup" has another one without 'Maybe'.
newtype Last a = Last {getLast :: Maybe a} deriving (Eq, Ord, Read, Show, Functor, Foldable, Traversable)

instance Semigroup (Last a) where
  a <> Last Nothing = a
  _ <> b = b

instance Monoid (Last a) where mempty = Last Nothing

instance Applicative Last where pure = Last . Just; (<*>) = ap

instance Monad Last where Last m >>= k = Last (m >>= getLast . k)

-- | Joined by '(<|>)'.
newtype Alt f a = Alt {getAlt :: f a} deriving (Eq, Ord, Read, Show)

deriving newtype instance (Num (f a)) => Num (Alt f a)

deriving newtype instance (Enum (f a)) => Enum (Alt f a)

instance (Functor f) => Functor (Alt f) where fmap f (Alt a) = Alt (fmap f a)

instance (Applicative f) => Applicative (Alt f) where pure = Alt . pure; Alt f <*> Alt a = Alt (f <*> a)

instance (Alternative f) => Alternative (Alt f) where empty = Alt empty; Alt a <|> Alt b = Alt (a <|> b)

instance (Monad f) => Monad (Alt f) where Alt m >>= k = Alt (m >>= getAlt . k)

instance (MonadPlus f) => MonadPlus (Alt f)

instance (Foldable f) => Foldable (Alt f) where foldMap f (Alt a) = foldMap f a

instance (Traversable f) => Traversable (Alt f) where traverse f (Alt a) = Alt <$> traverse f a

instance (Alternative f) => Semigroup (Alt f a) where Alt a <> Alt b = Alt (a <|> b)

instance (Alternative f) => Monoid (Alt f a) where mempty = Alt empty

-- | Results of actions, joined.
newtype Ap f a = Ap {getAp :: f a} deriving (Eq, Ord, Read, Show)

deriving newtype instance (Enum (f a)) => Enum (Ap f a)

instance (Functor f) => Functor (Ap f) where fmap f (Ap a) = Ap (fmap f a)

instance (Applicative f) => Applicative (Ap f) where pure = Ap . pure; Ap f <*> Ap a = Ap (f <*> a)

instance (Alternative f) => Alternative (Ap f) where empty = Ap empty; Ap a <|> Ap b = Ap (a <|> b)

instance (Monad f) => Monad (Ap f) where Ap m >>= k = Ap (m >>= getAp . k)

instance (MonadFail f) => MonadFail (Ap f) where fail = Ap . fail

instance (MonadPlus f) => MonadPlus (Ap f)

instance (Foldable f) => Foldable (Ap f) where foldMap f (Ap a) = foldMap f a

instance (Traversable f) => Traversable (Ap f) where traverse f (Ap a) = Ap <$> traverse f a

instance (Applicative f, Semigroup a) => Semigroup (Ap f a) where Ap x <> Ap y = Ap (liftA2 (<>) x y)

instance (Applicative f, Monoid a) => Monoid (Ap f a) where mempty = Ap (pure mempty)

instance (Applicative f, Bounded a) => Bounded (Ap f a) where minBound = pure minBound; maxBound = pure maxBound

instance (Applicative f, Num a) => Num (Ap f a) where
  (+) = liftA2 (+)
  (*) = liftA2 (*)
  negate = fmap negate
  fromInteger = pure . fromInteger
  abs = fmap abs
  signum = fmap signum
