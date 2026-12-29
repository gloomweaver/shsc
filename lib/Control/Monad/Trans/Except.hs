module Control.Monad.Trans.Except (Except, except, runExcept, ExceptT (..), runExceptT, withExceptT, throwE, catchE) where

import Control.Applicative
import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.Trans.Class
import Data.Functor.Identity

newtype ExceptT e m a = ExceptT (m (Either e a))

type Except e = ExceptT e Identity

runExceptT :: ExceptT e m a -> m (Either e a)
runExceptT (ExceptT m) = m

except :: (Monad m) => Either e a -> ExceptT e m a
except m = ExceptT (return m)

runExcept :: Except e a -> Either e a
runExcept (ExceptT m) = runIdentity m

instance (Functor m) => Functor (ExceptT e m) where fmap f = ExceptT . fmap (fmap f) . runExceptT

instance (Monad m) => Applicative (ExceptT e m) where
  pure a = ExceptT (return (Right a))
  f <*> v = f >>= \g -> fmap g v

instance (Monad m) => Monad (ExceptT e m) where m >>= k = ExceptT (runExceptT m >>= either (return . Left) (runExceptT . k))

instance (MonadFail m) => MonadFail (ExceptT e m) where fail = ExceptT . fail

instance (Monad m, Monoid e) => Alternative (ExceptT e m) where
  empty = ExceptT (return (Left mempty))
  ExceptT mx <|> ExceptT my = ExceptT (mx >>= either (\e -> liftM (either (Left . mappend e) Right) my) (return . Right))

instance (Monad m, Monoid e) => MonadPlus (ExceptT e m)

instance MonadTrans (ExceptT e) where lift = ExceptT . liftM Right

instance (MonadIO m) => MonadIO (ExceptT e m) where liftIO = lift . liftIO

withExceptT :: (Functor m) => (e -> e') -> ExceptT e m a -> ExceptT e' m a
withExceptT f = ExceptT . fmap (either (Left . f) Right) . runExceptT

throwE :: (Monad m) => e -> ExceptT e m a
throwE = ExceptT . return . Left

catchE :: (Monad m) => ExceptT e m a -> (e -> ExceptT e' m a) -> ExceptT e' m a
m `catchE` h = ExceptT (runExceptT m >>= either (runExceptT . h) (return . Right))
