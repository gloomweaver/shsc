-- | Walking over both parameters of a type.
module Data.Bitraversable (Bitraversable (..), bisequenceA, bisequence, bimapM, firstA, secondA, bifor, biforM, bimapAccumL, bimapAccumR, bimapAccumM, biforAccumM, bimapDefault, bifoldMapDefault, Bifunctor (..), Bifoldable (..)) where

import Data.Bifoldable
import Data.Bifunctor
import Data.Functor.Const (Const (..))
import Data.Functor.Identity (Identity (..))
import Shsc.State

class (Bifunctor t, Bifoldable t) => Bitraversable t where
  bitraverse :: (Applicative f) => (a -> f c) -> (b -> f d) -> t a b -> f (t c d)

instance Bitraversable (,) where bitraverse f g ~(a, b) = (,) <$> f a <*> g b

instance Bitraversable ((,,) x) where bitraverse f g ~(x, a, b) = (,,) x <$> f a <*> g b

instance Bitraversable ((,,,) x y) where bitraverse f g ~(x, y, a, b) = (,,,) x y <$> f a <*> g b

instance Bitraversable ((,,,,) x y z) where bitraverse f g ~(x, y, z, a, b) = (,,,,) x y z <$> f a <*> g b

instance Bitraversable Either where
  bitraverse f _ (Left a) = Left <$> f a
  bitraverse _ g (Right b) = Right <$> g b

instance Bitraversable Const where bitraverse f _ (Const a) = Const <$> f a

bisequenceA, bisequence :: (Bitraversable t, Applicative f) => t (f a) (f b) -> f (t a b)
bisequenceA = bitraverse id id
bisequence = bitraverse id id

bimapM :: (Bitraversable t, Applicative f) => (a -> f c) -> (b -> f d) -> t a b -> f (t c d)
bimapM = bitraverse

firstA :: (Bitraversable t, Applicative f) => (a -> f c) -> t a b -> f (t c b)
firstA f = bitraverse f pure

secondA :: (Bitraversable t, Applicative f) => (b -> f c) -> t a b -> f (t a c)
secondA = bitraverse pure

bifor, biforM :: (Bitraversable t, Applicative f) => t a b -> (a -> f c) -> (b -> f d) -> f (t c d)
bifor t f g = bitraverse f g t
biforM = bifor

bimapAccumL, bimapAccumR :: (Bitraversable t) => (a -> b -> (a, c)) -> (a -> d -> (a, e)) -> a -> t b d -> (a, t c e)
bimapAccumL f g s t = runStateL (bitraverse (StateL . flip f) (StateL . flip g) t) s
bimapAccumR f g s t = runStateR (bitraverse (StateR . flip f) (StateR . flip g) t) s

bimapAccumM :: (Monad m, Bitraversable t) => (a -> b -> m (a, c)) -> (a -> d -> m (a, e)) -> a -> t b d -> m (a, t c e)
bimapAccumM f g s t = runStateT (bitraverse (StateT . flip f) (StateT . flip g) t) s

biforAccumM :: (Monad m, Bitraversable t) => a -> t b d -> (a -> b -> m (a, c)) -> (a -> d -> m (a, e)) -> m (a, t c e)
biforAccumM s t f g = bimapAccumM f g s t

bimapDefault :: (Bitraversable t) => (a -> b) -> (c -> d) -> t a c -> t b d
bimapDefault f g = runIdentity . bitraverse (Identity . f) (Identity . g)

bifoldMapDefault :: (Bitraversable t, Monoid m) => (a -> m) -> (b -> m) -> t a b -> m
bifoldMapDefault f g = getConst . bitraverse (Const . f) (Const . g)
