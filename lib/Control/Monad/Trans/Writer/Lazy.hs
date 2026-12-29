module Control.Monad.Trans.Writer.Lazy (Writer, writer, runWriter, execWriter, WriterT (..), execWriterT, tell, listen, censor) where

import Control.Monad.IO.Class
import Control.Monad.Trans.Class
import Data.Functor.Identity

newtype WriterT w m a = WriterT {runWriterT :: m (a, w)}

type Writer w = WriterT w Identity

instance (Functor m) => Functor (WriterT w m) where fmap f = WriterT . fmap (\ ~(a, w) -> (f a, w)) . runWriterT

instance (Monoid w, Applicative m) => Applicative (WriterT w m) where
  pure a = WriterT (pure (a, mempty))
  f <*> v = WriterT (liftA2 (\ ~(a, w) ~(b, w') -> (a b, w <> w')) (runWriterT f) (runWriterT v))

instance (Monoid w, Monad m) => Monad (WriterT w m) where
  m >>= k = WriterT (runWriterT m >>= \ ~(a, w) -> runWriterT (k a) >>= \ ~(b, w') -> return (b, w <> w'))

instance (Monoid w) => MonadTrans (WriterT w) where lift m = WriterT (m >>= \a -> return (a, mempty))

instance (Monoid w, MonadIO m) => MonadIO (WriterT w m) where liftIO = lift . liftIO

writer :: (Monad m) => (a, w) -> WriterT w m a
writer = WriterT . return

runWriter :: Writer w a -> (a, w)
runWriter = runIdentity . runWriterT

execWriter :: Writer w a -> w
execWriter = snd . runWriter

execWriterT :: (Monad m) => WriterT w m a -> m w
execWriterT m = runWriterT m >>= \ ~(_, w) -> return w

tell :: (Monad m) => w -> WriterT w m ()
tell w = writer ((), w)

listen :: (Monad m) => WriterT w m a -> WriterT w m (a, w)
listen m = WriterT (runWriterT m >>= \ ~(a, w) -> return ((a, w), w))

censor :: (Monad m) => (w -> w) -> WriterT w m a -> WriterT w m a
censor f m = WriterT (runWriterT m >>= \ ~(a, w) -> return (a, f w))
