{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | A functor that adds nothing.
module Data.Functor.Identity (Identity (..)) where

import Control.Monad.Fix
import Shsc.Base (IsString, Ix)

-- | Only the value. It serves where a monad is asked for but no effect is needed.
newtype Identity a = Identity {runIdentity :: a}
  deriving newtype (Eq, Ord, Bounded, Enum, Num, Real, Integral, Fractional, Floating, RealFrac, RealFloat, Ix, IsString, Semigroup, Monoid)

instance (Show a) => Show (Identity a) where
  showsPrec d (Identity x) = showParen (d >= 11) (showString "Identity " . showsPrec 11 x)

instance (Read a) => Read (Identity a) where
  readsPrec d = readParen (d > 10) (\r -> [(Identity x, t) | ("Identity", s) <- lex r, (x, t) <- readsPrec 11 s])

instance Functor Identity where fmap f (Identity a) = Identity (f a)

instance Applicative Identity where
  pure = Identity
  Identity f <*> Identity a = Identity (f a)

instance Monad Identity where m >>= k = k (runIdentity m)

instance MonadFix Identity where mfix f = Identity (fix (runIdentity . f))

instance Foldable Identity where
  foldMap f (Identity x) = f x
  foldr f z (Identity x) = f x z
  length _ = 1
  null _ = False
  elem x (Identity y) = x == y

instance Traversable Identity where traverse f (Identity x) = Identity <$> f x
