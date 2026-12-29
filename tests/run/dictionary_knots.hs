{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE UndecidableInstances #-}

module Main where

-- An instance with many defaults over an instance that is only known at run time: the
-- methods taken from the defaults use the dictionary that is being made.
class (Monad m) => MonadThings m where
  name :: m String
  name = pure "nobody"
  twice :: m a -> m [a]
  twice a = do x <- a; y <- a; pure [x, y]
  named :: a -> m (String, a)
  named = withName
  both :: a -> m [(String, a)]
  both = twice . named
  thrice :: (Show a) => a -> m [(String, a)]
  thrice a = do
    x <- named a
    ys <- both a
    n <- name
    if length n > 100 then pure ys else pure (x : ys ++ [(n ++ show a, a)])
  {-# NOINLINE thrice #-}

withName :: (MonadThings m) => a -> m (String, a)
withName a = (\n -> (n, a)) <$> name
{-# NOINLINE withName #-}

newtype Reader' r m a = Reader' {runReader' :: r -> m a}

instance (Functor m) => Functor (Reader' r m) where
  fmap f (Reader' g) = Reader' (fmap f . g)

instance (Applicative m) => Applicative (Reader' r m) where
  pure = Reader' . const . pure
  Reader' f <*> Reader' g = Reader' (\r -> f r <*> g r)

instance (Monad m) => Monad (Reader' r m) where
  Reader' f >>= k = Reader' (\r -> f r >>= \a -> runReader' (k a) r)

instance MonadThings IO where
  name = pure "io"

instance (Show r, MonadThings m) => MonadThings (Reader' r m) where
  name = Reader' (\r -> (++ show r) <$> name)
  twice = pairs

-- Needs a part of the context, which has to be evaluated first.
pairs :: (Monad m) => m a -> m [a]
pairs a = a >>= \x -> a >>= \y -> pure [x, y]
{-# NOINLINE pairs #-}

-- Nested to a depth that the compiler does not know.
nest :: (MonadThings m) => Int -> m String -> (String -> m ()) -> m ()
nest 0 a out = a >>= out
nest n a out = runReader' (nest (n - 1) (Reader' (const a) >>= \s -> (\x -> s ++ show x) <$> both n) (Reader' . const . out)) n
{-# NOINLINE nest #-}

-- The instance underneath is part of another one, and nobody has looked at it yet.
class (Show r, MonadThings m) => Has r m where
  has :: m r

instance Has Int IO where
  has = pure 7

under :: (Has r m) => m r -> (Reader' r m String -> Reader' r m [(String, String)]) -> m [(String, String)]
under r f = r >>= runReader' (f name)
{-# NOINLINE under #-}

through :: (Has r m) => r -> m [(String, Char)]
through = runReader' (thrice 'z')
{-# NOINLINE through #-}

main :: IO ()
main = do
  both 'x' >>= print
  runReader' (both 'y') (1 :: Int) >>= print
  mapM_ (\n -> nest n (pure "start ") putStrLn) [0 .. 3]
  through (5 :: Int) >>= print
  under (has :: IO Int) (>>= both) >>= print
  runReader' (thrice 'w') 'r' >>= print
  runReader' (runReader' (thrice 'v') 'q') 'r' >>= print
