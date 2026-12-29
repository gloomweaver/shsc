module Data.Functor.Identity (Identity (..)) where

newtype Identity a = Identity {runIdentity :: a} deriving (Eq, Ord)

instance (Show a) => Show (Identity a) where
  showsPrec d (Identity x) = showParen (d >= 11) (showString "Identity " . showsPrec 11 x)

instance Functor Identity where fmap f (Identity a) = Identity (f a)

instance Applicative Identity where
  pure = Identity
  Identity f <*> Identity a = Identity (f a)

instance Monad Identity where m >>= k = k (runIdentity m)

instance Foldable Identity where foldr f z (Identity x) = f x z

instance Traversable Identity where traverse f (Identity x) = Identity <$> f x

instance (Semigroup a) => Semigroup (Identity a) where Identity a <> Identity b = Identity (a <> b)

instance (Monoid a) => Monoid (Identity a) where mempty = Identity mempty
