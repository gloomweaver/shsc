{-# LANGUAGE DerivingStrategies, StandaloneDeriving, GeneralizedNewtypeDeriving, UndecidableInstances #-}

module Data.Functor.Compose (Compose (..)) where

import Control.Applicative (Alternative (..))
import Data.Functor.Classes
import Data.Type.Equality

infixr 9 `Compose`

newtype Compose f g a = Compose {getCompose :: f (g a)}

deriving instance (Eq (f (g a))) => Eq (Compose f g a)

deriving instance (Ord (f (g a))) => Ord (Compose f g a)

instance (Show (f (g a))) => Show (Compose f g a) where showsPrec d (Compose x) = showsUnaryWith showsPrec "Compose" d x

instance (Read (f (g a))) => Read (Compose f g a) where readsPrec = readsData (readsUnaryWith readsPrec "Compose" Compose)

deriving newtype instance (Semigroup (f (g a))) => Semigroup (Compose f g a)

deriving newtype instance (Monoid (f (g a))) => Monoid (Compose f g a)

deriving newtype instance (Bounded (f (g a))) => Bounded (Compose f g a)

deriving newtype instance (Enum (f (g a))) => Enum (Compose f g a)

deriving newtype instance (Num (f (g a))) => Num (Compose f g a)

deriving newtype instance (Real (f (g a))) => Real (Compose f g a)

deriving newtype instance (Integral (f (g a))) => Integral (Compose f g a)

deriving newtype instance (Fractional (f (g a))) => Fractional (Compose f g a)

deriving newtype instance (RealFrac (f (g a))) => RealFrac (Compose f g a)

deriving newtype instance (Floating (f (g a))) => Floating (Compose f g a)

deriving newtype instance (RealFloat (f (g a))) => RealFloat (Compose f g a)

instance (TestEquality f) => TestEquality (Compose f g) where
  testEquality (Compose x) (Compose y) = case testEquality x y of
    Just Refl -> Just Refl
    Nothing -> Nothing

instance (Eq1 f, Eq1 g) => Eq1 (Compose f g) where liftEq eq (Compose x) (Compose y) = liftEq (liftEq eq) x y

instance (Ord1 f, Ord1 g) => Ord1 (Compose f g) where liftCompare c (Compose x) (Compose y) = liftCompare (liftCompare c) x y

instance (Show1 f, Show1 g) => Show1 (Compose f g) where
  liftShowsPrec sp sl d (Compose x) = showsUnaryWith (liftShowsPrec (liftShowsPrec sp sl) (liftShowList sp sl)) "Compose" d x

instance (Read1 f, Read1 g) => Read1 (Compose f g) where
  liftReadsPrec rp rl = readsData (readsUnaryWith (liftReadsPrec (liftReadsPrec rp rl) (liftReadList rp rl)) "Compose" Compose)

instance (Functor f, Functor g) => Functor (Compose f g) where fmap f (Compose x) = Compose (fmap (fmap f) x)

instance (Foldable f, Foldable g) => Foldable (Compose f g) where
  foldMap f (Compose t) = foldMap (foldMap f) t
  foldr f z (Compose t) = foldr (\ga r -> foldr f r ga) z t

instance (Traversable f, Traversable g) => Traversable (Compose f g) where
  traverse f (Compose t) = Compose <$> traverse (traverse f) t

instance (Applicative f, Applicative g) => Applicative (Compose f g) where
  pure x = Compose (pure (pure x))
  Compose f <*> Compose x = Compose (liftA2 (<*>) f x)

instance (Alternative f, Applicative g) => Alternative (Compose f g) where
  empty = Compose empty
  Compose a <|> Compose b = Compose (a <|> b)
