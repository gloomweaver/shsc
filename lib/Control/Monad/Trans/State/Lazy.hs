module Control.Monad.Trans.State.Lazy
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

newtype StateT s m a = StateT {runStateT :: s -> m (a, s)}

type State s = StateT s Identity

instance (Functor m) => Functor (StateT s m) where
  fmap f m = StateT (\s -> fmap (\ ~(a, s') -> (f a, s')) (runStateT m s))

instance (Monad m) => Applicative (StateT s m) where
  pure a = StateT (\s -> return (a, s))
  StateT mf <*> StateT mx = StateT (\s -> mf s >>= \ ~(f, s') -> mx s' >>= \ ~(x, s'') -> return (f x, s''))
  m *> k = m >>= \_ -> k

instance (Monad m) => Monad (StateT s m) where
  m >>= k = StateT (\s -> runStateT m s >>= \ ~(a, s') -> runStateT (k a) s')

instance (MonadFail m) => MonadFail (StateT s m) where fail str = StateT (\_ -> fail str)

instance (MonadPlus m) => Alternative (StateT s m) where
  empty = StateT (\_ -> mzero)
  StateT m <|> StateT n = StateT (\s -> m s `mplus` n s)

instance (MonadPlus m) => MonadPlus (StateT s m)

instance (MonadFix m) => MonadFix (StateT s m) where mfix f = StateT (\s -> mfix (\ ~(a, _) -> runStateT (f a) s))

instance MonadTrans (StateT s) where lift m = StateT (\s -> m >>= \a -> return (a, s))

instance (MonadIO m) => MonadIO (StateT s m) where liftIO = lift . liftIO

state :: (Monad m) => (s -> (a, s)) -> StateT s m a
state f = StateT (return . f)

runState :: State s a -> s -> (a, s)
runState m = runIdentity . runStateT m

evalState :: State s a -> s -> a
evalState m s = fst (runState m s)

execState :: State s a -> s -> s
execState m s = snd (runState m s)

mapState :: ((a, s) -> (b, s)) -> State s a -> State s b
mapState f = mapStateT (Identity . f . runIdentity)

withState :: (s -> s) -> State s a -> State s a
withState = withStateT

evalStateT :: (Monad m) => StateT s m a -> s -> m a
evalStateT m s = runStateT m s >>= \ ~(a, _) -> return a

execStateT :: (Monad m) => StateT s m a -> s -> m s
execStateT m s = runStateT m s >>= \ ~(_, s') -> return s'

mapStateT :: (m (a, s) -> n (b, s)) -> StateT s m a -> StateT s n b
mapStateT f m = StateT (f . runStateT m)

withStateT :: (s -> s) -> StateT s m a -> StateT s m a
withStateT f m = StateT (runStateT m . f)

get :: (Monad m) => StateT s m s
get = state (\s -> (s, s))

put :: (Monad m) => s -> StateT s m ()
put s = state (\_ -> ((), s))

modify, modify' :: (Monad m) => (s -> s) -> StateT s m ()
modify f = state (\s -> ((), f s))
modify' f = get >>= \s -> put $! f s

gets :: (Monad m) => (s -> a) -> StateT s m a
gets f = state (\s -> (f s, s))
