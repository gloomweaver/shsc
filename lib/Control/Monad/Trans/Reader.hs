module Control.Monad.Trans.Reader (Reader, reader, runReader, mapReader, withReader, ReaderT (..), mapReaderT, withReaderT, ask, local, asks) where

import Control.Applicative
import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.Trans.Class
import Data.Functor.Identity

newtype ReaderT r m a = ReaderT {runReaderT :: r -> m a}

type Reader r = ReaderT r Identity

instance (Functor m) => Functor (ReaderT r m) where fmap f (ReaderT m) = ReaderT (fmap f . m)

instance (Applicative m) => Applicative (ReaderT r m) where
  pure a = ReaderT (\_ -> pure a)
  ReaderT f <*> ReaderT v = ReaderT (\r -> f r <*> v r)

instance (Monad m) => Monad (ReaderT r m) where m >>= k = ReaderT (\r -> runReaderT m r >>= \a -> runReaderT (k a) r)

instance (MonadFail m) => MonadFail (ReaderT r m) where fail s = ReaderT (\_ -> fail s)

instance (Alternative m) => Alternative (ReaderT r m) where
  empty = ReaderT (\_ -> empty)
  ReaderT m <|> ReaderT n = ReaderT (\r -> m r <|> n r)

instance (MonadPlus m) => MonadPlus (ReaderT r m)

instance MonadTrans (ReaderT r) where lift m = ReaderT (\_ -> m)

instance (MonadIO m) => MonadIO (ReaderT r m) where liftIO = lift . liftIO

reader :: (Monad m) => (r -> a) -> ReaderT r m a
reader f = ReaderT (return . f)

runReader :: Reader r a -> r -> a
runReader m = runIdentity . runReaderT m

mapReader :: (a -> b) -> Reader r a -> Reader r b
mapReader f = mapReaderT (Identity . f . runIdentity)

withReader :: (r' -> r) -> Reader r a -> Reader r' a
withReader = withReaderT

mapReaderT :: (m a -> n b) -> ReaderT r m a -> ReaderT r n b
mapReaderT f m = ReaderT (f . runReaderT m)

withReaderT :: (r' -> r) -> ReaderT r m a -> ReaderT r' m a
withReaderT f m = ReaderT (runReaderT m . f)

ask :: (Monad m) => ReaderT r m r
ask = ReaderT return

local :: (r -> r) -> ReaderT r m a -> ReaderT r m a
local = withReaderT

asks :: (Monad m) => (r -> a) -> ReaderT r m a
asks f = ReaderT (return . f)
