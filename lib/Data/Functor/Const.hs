{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | A functor that holds something else than it says.
module Data.Functor.Const (Const (..)) where

import Shsc.Base (IsString, Ix)

-- | Holds the first type and ignores the second.
newtype Const a b = Const {getConst :: a}
  deriving newtype (Eq, Ord, Bounded, Enum, Num, Real, Integral, Fractional, Floating, RealFrac, RealFloat, Ix, IsString, Semigroup, Monoid)

instance (Show a) => Show (Const a b) where
  showsPrec d (Const x) = showParen (d >= 11) (showString "Const " . showsPrec 11 x)

instance (Read a) => Read (Const a b) where
  readsPrec d = readParen (d > 10) (\r -> [(Const x, t) | ("Const", s) <- lex r, (x, t) <- readsPrec 11 s])

instance Functor (Const m) where fmap _ (Const v) = Const v

instance Foldable (Const m) where foldr _ z _ = z

instance Traversable (Const m) where traverse _ (Const m) = pure (Const m)

instance (Monoid m) => Applicative (Const m) where
  pure _ = Const mempty
  Const f <*> Const v = Const (f <> v)
