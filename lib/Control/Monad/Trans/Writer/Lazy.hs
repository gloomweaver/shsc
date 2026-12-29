-- | Computations that also collect something, such as messages.
module Control.Monad.Trans.Writer.Lazy (Writer, writer, runWriter, execWriter, WriterT (..), execWriterT, tell, listen, censor) where

import Control.Monad.IO.Class
import Control.Monad.Trans.Class
import Data.Functor.Identity

-- | A computation on top of the monad @m@ that collects a @w@. For sums and counts a state
-- is better, as what is collected is not evaluated on the way.
newtype WriterT w m a = WriterT {runWriterT :: m (a, w)}

-- | A computation that collects a @w@ and has no other effects.
type Writer w = WriterT w Identity

instance (Functor m) => Functor (WriterT w m) where
  fmap f = WriterT . fmap (\ ~(a, w) -> (f a, w)) . runWriterT
  {-# INLINE fmap #-}

instance (Monoid w, Applicative m) => Applicative (WriterT w m) where
  pure a = WriterT (pure (a, mempty))
  {-# INLINE pure #-}
  f <*> v = WriterT (liftA2 (\ ~(a, w) ~(b, w') -> (a b, w <> w')) (runWriterT f) (runWriterT v))
  {-# INLINE (<*>) #-}

instance (Monoid w, Monad m) => Monad (WriterT w m) where
  m >>= k = WriterT (runWriterT m >>= \ ~(a, w) -> runWriterT (k a) >>= \ ~(b, w') -> return (b, w <> w'))
  {-# INLINE (>>=) #-}

instance (Monoid w) => MonadTrans (WriterT w) where
  lift m = WriterT (m >>= \a -> return (a, mempty))
  {-# INLINE lift #-}

instance (Monoid w, MonadIO m) => MonadIO (WriterT w m) where
  liftIO = lift . liftIO
  {-# INLINE liftIO #-}

-- | Makes a step from a result and what to add.
writer :: (Monad m) => (a, w) -> WriterT w m a
writer = WriterT . return
{-# INLINE writer #-}

-- | Runs a computation; gives its result and what was collected.
--
-- >>> runWriter (do { tell ["start"]; tell ["end"]; pure 5 })
-- (5,["start","end"])
runWriter :: Writer w a -> (a, w)
runWriter = runIdentity . runWriterT
{-# INLINE runWriter #-}

-- | Runs a computation and gives only what was collected.
execWriter :: Writer w a -> w
execWriter = snd . runWriter
{-# INLINE execWriter #-}

-- | Like 'execWriter', on top of another monad.
execWriterT :: (Monad m) => WriterT w m a -> m w
execWriterT m = runWriterT m >>= \ ~(_, w) -> return w
{-# INLINE execWriterT #-}

-- | Adds something to what is collected.
tell :: (Monad m) => w -> WriterT w m ()
tell w = writer ((), w)
{-# INLINE tell #-}

-- | Also gives what a part of the computation collects.
listen :: (Monad m) => WriterT w m a -> WriterT w m (a, w)
listen m = WriterT (runWriterT m >>= \ ~(a, w) -> return ((a, w), w))
{-# INLINE listen #-}

-- | Changes what a part of the computation collects.
censor :: (Monad m) => (w -> w) -> WriterT w m a -> WriterT w m a
censor f m = WriterT (runWriterT m >>= \ ~(a, w) -> return (a, f w))
{-# INLINE censor #-}
