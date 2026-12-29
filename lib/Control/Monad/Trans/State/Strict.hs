-- | Computations with a state that is handed on from step to step.
module Control.Monad.Trans.State.Strict
  ( State,
    state,
    runState,
    evalState,
    execState,
    mapState,
    withState,
    StateT (..),
    evalStateT,
    execStateT,
    mapStateT,
    withStateT,
    get,
    put,
    modify,
    modify',
    gets,
  )
where

import Control.Applicative
import Control.Monad
import Control.Monad.Fix
import Control.Monad.IO.Class
import Control.Monad.Trans.Class
import Data.Functor.Identity

-- | A computation with a state of type @s@ on top of the monad @m@.
newtype StateT s m a = StateT {runStateT :: s -> m (a, s)}

-- | A computation with a state of type @s@ and no other effects.
type State s = StateT s Identity

instance (Functor m) => Functor (StateT s m) where
  fmap f m = StateT (\s -> fmap (\(a, s') -> (f a, s')) (runStateT m s))
  {-# INLINE fmap #-}

instance (Monad m) => Applicative (StateT s m) where
  pure a = StateT (\s -> return (a, s))
  {-# INLINE pure #-}
  StateT mf <*> StateT mx = StateT (\s -> mf s >>= \(f, s') -> mx s' >>= \(x, s'') -> return (f x, s''))
  {-# INLINE (<*>) #-}
  m *> k = m >>= \_ -> k
  {-# INLINE (*>) #-}

instance (Monad m) => Monad (StateT s m) where
  m >>= k = StateT (\s -> runStateT m s >>= \(a, s') -> runStateT (k a) s')
  {-# INLINE (>>=) #-}

instance (MonadFail m) => MonadFail (StateT s m) where
  fail str = StateT (\_ -> fail str)
  {-# INLINE fail #-}

instance (MonadPlus m) => Alternative (StateT s m) where
  empty = StateT (\_ -> mzero)
  {-# INLINE empty #-}
  StateT m <|> StateT n = StateT (\s -> m s `mplus` n s)
  {-# INLINE (<|>) #-}

instance (MonadPlus m) => MonadPlus (StateT s m)

instance (MonadFix m) => MonadFix (StateT s m) where
  mfix f = StateT (\s -> mfix (\ ~(a, _) -> runStateT (f a) s))
  {-# INLINE mfix #-}

instance MonadTrans (StateT s) where
  lift m = StateT (\s -> m >>= \a -> return (a, s))
  {-# INLINE lift #-}

instance (MonadIO m) => MonadIO (StateT s m) where
  liftIO = lift . liftIO
  {-# INLINE liftIO #-}

-- | Makes a step from a function that gives a result and the new state.
state :: (Monad m) => (s -> (a, s)) -> StateT s m a
state f = StateT (return . f)
{-# INLINE state #-}

-- | Runs a computation from a first state; gives its result and the last state.
--
-- >>> runState (do { n <- get; put (n + 1); pure (n * 2) }) 5
-- (10,6)
runState :: State s a -> s -> (a, s)
runState m = runIdentity . runStateT m
{-# INLINE runState #-}

-- | Runs a computation and gives only its result.
evalState :: State s a -> s -> a
evalState m s = fst (runState m s)
{-# INLINE evalState #-}

-- | Runs a computation and gives only the last state.
--
-- >>> execState (mapM_ (\x -> modify' (+ x)) [1 .. 10]) 0
-- 55
execState :: State s a -> s -> s
execState m s = snd (runState m s)
{-# INLINE execState #-}

mapState :: ((a, s) -> (b, s)) -> State s a -> State s b
mapState f = mapStateT (Identity . f . runIdentity)
{-# INLINE mapState #-}

-- | Changes the state before a computation.
withState :: (s -> s) -> State s a -> State s a
withState = withStateT
{-# INLINE withState #-}

-- | Like 'evalState', on top of another monad.
evalStateT :: (Monad m) => StateT s m a -> s -> m a
evalStateT m s = runStateT m s >>= \(a, _) -> return a
{-# INLINE evalStateT #-}

-- | Like 'execState', on top of another monad.
execStateT :: (Monad m) => StateT s m a -> s -> m s
execStateT m s = runStateT m s >>= \(_, s') -> return s'
{-# INLINE execStateT #-}

mapStateT :: (m (a, s) -> n (b, s)) -> StateT s m a -> StateT s n b
mapStateT f m = StateT (f . runStateT m)
{-# INLINE mapStateT #-}

withStateT :: (s -> s) -> StateT s m a -> StateT s m a
withStateT f m = StateT (runStateT m . f)
{-# INLINE withStateT #-}

-- | The state at this point.
get :: (Monad m) => StateT s m s
get = state (\s -> (s, s))
{-# INLINE get #-}

-- | Replaces the state.
put :: (Monad m) => s -> StateT s m ()
put s = state (\_ -> ((), s))
{-# INLINE put #-}

-- | Changes the state with a function and evaluates it.
modify' :: (Monad m) => (s -> s) -> StateT s m ()
-- | Changes the state with a function. It is not evaluated, so many changes pile up in
-- memory; 'modify'' avoids that.
modify :: (Monad m) => (s -> s) -> StateT s m ()
modify f = state (\s -> ((), f s))
{-# INLINE modify #-}
modify' f = get >>= \s -> put $! f s
{-# INLINE modify' #-}

-- | Something computed from the state.
gets :: (Monad m) => (s -> a) -> StateT s m a
gets f = state (\s -> (f s, s))
{-# INLINE gets #-}
