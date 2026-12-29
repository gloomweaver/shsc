module Data.Bifoldable1 (Bifoldable1 (..)) where

import Data.Bifoldable (Bifoldable (..))
import Data.Functor.Const (Const (..))
import Data.Semigroup (Arg (..))

class (Bifoldable t) => Bifoldable1 t where
  bifoldMap1 :: (Semigroup m) => (a -> m) -> (b -> m) -> t a b -> m
  bifold1 :: (Semigroup m) => t m m -> m
  bifold1 = bifoldMap1 id id

instance Bifoldable1 Arg where bifoldMap1 f g (Arg a b) = f a <> g b

instance Bifoldable1 Either where
  bifoldMap1 f _ (Left x) = f x
  bifoldMap1 _ g (Right y) = g y

instance Bifoldable1 (,) where bifoldMap1 f g (x, y) = f x <> g y

instance Bifoldable1 ((,,) x) where bifoldMap1 f g (_, x, y) = f x <> g y

instance Bifoldable1 ((,,,) x y) where bifoldMap1 f g (_, _, x, y) = f x <> g y

instance Bifoldable1 ((,,,,) x y z) where bifoldMap1 f g (_, _, _, x, y) = f x <> g y

instance Bifoldable1 Const where bifoldMap1 f _ (Const x) = f x
