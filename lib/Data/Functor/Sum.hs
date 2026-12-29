{-# LANGUAGE StandaloneDeriving, UndecidableInstances #-}

module Data.Functor.Sum (Sum (..)) where

import Data.Functor.Classes

data Sum f g a = InL (f a) | InR (g a)

deriving instance (Eq (f a), Eq (g a)) => Eq (Sum f g a)

deriving instance (Ord (f a), Ord (g a)) => Ord (Sum f g a)

deriving instance (Read (f a), Read (g a)) => Read (Sum f g a)

deriving instance (Show (f a), Show (g a)) => Show (Sum f g a)

instance (Eq1 f, Eq1 g) => Eq1 (Sum f g) where
  liftEq eq (InL a) (InL b) = liftEq eq a b
  liftEq eq (InR a) (InR b) = liftEq eq a b
  liftEq _ _ _ = False

instance (Ord1 f, Ord1 g) => Ord1 (Sum f g) where
  liftCompare c (InL a) (InL b) = liftCompare c a b
  liftCompare _ (InL _) (InR _) = LT
  liftCompare _ (InR _) (InL _) = GT
  liftCompare c (InR a) (InR b) = liftCompare c a b

instance (Read1 f, Read1 g) => Read1 (Sum f g) where
  liftReadsPrec rp rl = readsData (readsUnaryWith (liftReadsPrec rp rl) "InL" InL `mappend` readsUnaryWith (liftReadsPrec rp rl) "InR" InR)

instance (Show1 f, Show1 g) => Show1 (Sum f g) where
  liftShowsPrec sp sl d (InL x) = showsUnaryWith (liftShowsPrec sp sl) "InL" d x
  liftShowsPrec sp sl d (InR x) = showsUnaryWith (liftShowsPrec sp sl) "InR" d x

instance (Functor f, Functor g) => Functor (Sum f g) where
  fmap f (InL x) = InL (fmap f x)
  fmap f (InR y) = InR (fmap f y)

instance (Foldable f, Foldable g) => Foldable (Sum f g) where
  foldMap f (InL x) = foldMap f x
  foldMap f (InR y) = foldMap f y

instance (Traversable f, Traversable g) => Traversable (Sum f g) where
  traverse f (InL x) = InL <$> traverse f x
  traverse f (InR y) = InR <$> traverse f y
