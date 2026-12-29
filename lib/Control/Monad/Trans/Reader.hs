-- | Computations that can read a value, such as settings, without passing it everywhere.
module Control.Monad.Trans.Reader (Reader, reader, runReader, mapReader, withReader, ReaderT (..), mapReaderT, withReaderT, ask, local, asks) where

import Control.Applicative
import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.Trans.Class
import Data.Functor.Identity

-- | A computation that can read an @r@, on top of the monad @m@.
newtype ReaderT r m a = ReaderT {runReaderT :: r -> m a}

-- | A computation that can read an @r@ and has no other effects.
type Reader r = ReaderT r Identity

instance (Functor m) => Functor (ReaderT r m) where
  fmap f (ReaderT m) = ReaderT (fmap f . m)
  {-# INLINE fmap #-}

instance (Applicative m) => Applicative (ReaderT r m) where
  pure a = ReaderT (\_ -> pure a)
  {-# INLINE pure #-}
  ReaderT f <*> ReaderT v = ReaderT (\r -> f r <*> v r)
  {-# INLINE (<*>) #-}

instance (Monad m) => Monad (ReaderT r m) where
  m >>= k = ReaderT (\r -> runReaderT m r >>= \a -> runReaderT (k a) r)
  {-# INLINE (>>=) #-}

instance (MonadFail m) => MonadFail (ReaderT r m) where
  fail s = ReaderT (\_ -> fail s)
  {-# INLINE fail #-}

instance (Alternative m) => Alternative (ReaderT r m) where
  empty = ReaderT (\_ -> empty)
  {-# INLINE empty #-}
  ReaderT m <|> ReaderT n = ReaderT (\r -> m r <|> n r)
  {-# INLINE (<|>) #-}

instance (MonadPlus m) => MonadPlus (ReaderT r m)

instance MonadTrans (ReaderT r) where
  lift m = ReaderT (\_ -> m)
  {-# INLINE lift #-}

instance (MonadIO m) => MonadIO (ReaderT r m) where
  liftIO = lift . liftIO
  {-# INLINE liftIO #-}

-- | Makes a step from a function of the value.
reader :: (Monad m) => (r -> a) -> ReaderT r m a
reader f = ReaderT (return . f)
{-# INLINE reader #-}

-- | Runs a computation with this value to read.
--
-- >>> runReader (do { a <- ask; b <- local (* 2) ask; pure (a, b) }) 5
-- (5,10)
runReader :: Reader r a -> r -> a
runReader m = runIdentity . runReaderT m
{-# INLINE runReader #-}

mapReader :: (a -> b) -> Reader r a -> Reader r b
mapReader f = mapReaderT (Identity . f . runIdentity)
{-# INLINE mapReader #-}

-- | Changes the value for a computation, also to one of another type.
withReader :: (r' -> r) -> Reader r a -> Reader r' a
withReader = withReaderT
{-# INLINE withReader #-}

mapReaderT :: (m a -> n b) -> ReaderT r m a -> ReaderT r n b
mapReaderT f m = ReaderT (f . runReaderT m)
{-# INLINE mapReaderT #-}

-- | Changes the value for a computation, also to one of another type.
withReaderT :: (r' -> r) -> ReaderT r m a -> ReaderT r' m a
withReaderT f m = ReaderT (runReaderT m . f)
{-# INLINE withReaderT #-}

-- | The value.
ask :: (Monad m) => ReaderT r m r
ask = ReaderT return
{-# INLINE ask #-}

-- | Changes the value for a part of the computation.
local :: (r -> r) -> ReaderT r m a -> ReaderT r m a
local = withReaderT
{-# INLINE local #-}

-- | Something computed from the value.
asks :: (Monad m) => (r -> a) -> ReaderT r m a
asks f = ReaderT (return . f)
{-# INLINE asks #-}
