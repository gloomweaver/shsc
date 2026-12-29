-- | Changing both sides of pairs and of 'Either'.
module Data.Bifunctor (Bifunctor (..)) where

import Data.Functor.Const (Const (..))

-- | Types with two sides that a function can be applied to.
class Bifunctor p where
  {-# MINIMAL bimap | first, second #-}

  -- | Applies one function to each side.
  --
  -- >>> bimap length show ("abc", 5)
  -- (3,"5")
  bimap :: (a -> b) -> (c -> d) -> p a c -> p b d
  bimap f g = first f . second g

  -- | Applies a function to the first side.
  --
  -- >>> first (+ 1) (1, 'a')
  -- (2,'a')
  first :: (a -> b) -> p a c -> p b c
  first f = bimap f id

  -- | Applies a function to the second side, like 'fmap'.
  second :: (b -> c) -> p a b -> p a c
  second = bimap id

instance Bifunctor (,) where bimap f g ~(a, b) = (f a, g b)

instance Bifunctor ((,,) x) where bimap f g ~(x, a, b) = (x, f a, g b)

instance Bifunctor ((,,,) x y) where bimap f g ~(x, y, a, b) = (x, y, f a, g b)

instance Bifunctor ((,,,,) x y z) where bimap f g ~(x, y, z, a, b) = (x, y, z, f a, g b)

instance Bifunctor ((,,,,,) x y z w) where bimap f g ~(x, y, z, w, a, b) = (x, y, z, w, f a, g b)

instance Bifunctor ((,,,,,,) x y z w v) where bimap f g ~(x, y, z, w, v, a, b) = (x, y, z, w, v, f a, g b)

instance Bifunctor Either where
  bimap f _ (Left a) = Left (f a)
  bimap _ g (Right b) = Right (g b)

instance Bifunctor Const where bimap f _ (Const a) = Const (f a)
