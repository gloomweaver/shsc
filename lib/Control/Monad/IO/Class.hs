-- | Monads that can run actions of 'IO'.
module Control.Monad.IO.Class (MonadIO (..)) where

-- | Monads with 'IO' at the bottom. 'liftIO' runs an action in them, however many layers lie
-- between.
class (Monad m) => MonadIO m where liftIO :: IO a -> m a

instance MonadIO IO where liftIO = id
