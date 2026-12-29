{-# LANGUAGE NoImplicitPrelude #-}

-- | State from the left, from the right, and with effects, for `mapAccumL` and its family.
module Shsc.State where

import Shsc.Base

newtype StateL s a = StateL (s -> (s, a))

runStateL :: StateL s a -> s -> (s, a)
runStateL (StateL f) = f

instance Functor (StateL s) where fmap f (StateL k) = StateL (\s -> let (s', v) = k s in (s', f v))

instance Applicative (StateL s) where
  pure x = StateL (\s -> (s, x))
  StateL kf <*> StateL kv = StateL (\s -> let (s', f) = kf s; (s'', v) = kv s' in (s'', f v))
  liftA2 f (StateL kx) (StateL ky) = StateL (\s -> let (s', x) = kx s; (s'', y) = ky s' in (s'', f x y))

newtype StateR s a = StateR (s -> (s, a))

runStateR :: StateR s a -> s -> (s, a)
runStateR (StateR f) = f

instance Functor (StateR s) where fmap f (StateR k) = StateR (\s -> let (s', v) = k s in (s', f v))

instance Applicative (StateR s) where
  pure x = StateR (\s -> (s, x))
  StateR kf <*> StateR kv = StateR (\s -> let (s', v) = kv s; (s'', f) = kf s' in (s'', f v))
  liftA2 f (StateR kx) (StateR ky) = StateR (\s -> let (s', y) = ky s; (s'', x) = kx s' in (s'', f x y))

newtype StateT s m a = StateT (s -> m (s, a))

runStateT :: StateT s m a -> s -> m (s, a)
runStateT (StateT f) = f

instance (Monad m) => Functor (StateT s m) where fmap = liftM

instance (Monad m) => Applicative (StateT s m) where
  pure a = StateT (\s -> return (s, a))
  StateT mf <*> StateT mx = StateT (\s -> mf s >>= \(s', f) -> mx s' >>= \(s'', x) -> return (s'', f x))

instance (Monad m) => Monad (StateT s m) where
  m >>= k = StateT (\s -> runStateT m s >>= \(s', a) -> runStateT (k a) s')

-- | Like 'mapAccumL', from right to left.
mapAccumR :: (Traversable t) => (s -> a -> (s, b)) -> s -> t a -> (s, t b)
-- | Goes from left to right with a running value and rebuilds the structure on the way.
--
-- >>> mapAccumL (\sum x -> (sum + x, sum + x)) 0 [1, 2, 3]
-- (6,[1,3,6])
mapAccumL :: (Traversable t) => (s -> a -> (s, b)) -> s -> t a -> (s, t b)
mapAccumL f s t = runStateL (traverse (\a -> StateL (\s' -> f s' a)) t) s
mapAccumR f s t = runStateR (traverse (\a -> StateR (\s' -> f s' a)) t) s
