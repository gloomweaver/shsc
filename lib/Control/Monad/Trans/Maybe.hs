-- | Computations on top of another monad that may end without a result.
module Control.Monad.Trans.Maybe (MaybeT (..), hoistMaybe) where

import Control.Applicative
import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.Trans.Class

-- | A computation on top of the monad @m@ that stops at the first 'Nothing'.
newtype MaybeT m a = MaybeT {runMaybeT :: m (Maybe a)}

instance (Functor m) => Functor (MaybeT m) where fmap f = MaybeT . fmap (fmap f) . runMaybeT

instance (Monad m) => Applicative (MaybeT m) where
  pure = MaybeT . return . Just
  mf <*> mx = mf >>= \f -> fmap f mx

instance (Monad m) => Monad (MaybeT m) where x >>= f = MaybeT (runMaybeT x >>= maybe (return Nothing) (runMaybeT . f))

instance (Monad m) => MonadFail (MaybeT m) where fail _ = MaybeT (return Nothing)

instance (Monad m) => Alternative (MaybeT m) where
  empty = MaybeT (return Nothing)
  MaybeT x <|> MaybeT y = MaybeT (x >>= maybe y (return . Just))

instance (Monad m) => MonadPlus (MaybeT m)

instance MonadTrans MaybeT where lift = MaybeT . liftM Just

instance (MonadIO m) => MonadIO (MaybeT m) where liftIO = lift . liftIO

-- | Goes on with the value, or stops at 'Nothing'.
hoistMaybe :: (Applicative m) => Maybe b -> MaybeT m b
hoistMaybe = MaybeT . pure
